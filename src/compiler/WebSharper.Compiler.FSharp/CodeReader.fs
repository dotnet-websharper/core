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

module internal rec WebSharper.Compiler.FSharp.CodeReader

open FSharp.Compiler.Symbols
 
open WebSharper.Core
open WebSharper.Core.AST
open WebSharper.Compiler
open System.Collections.Generic

module M = WebSharper.Core.Metadata
module A = WebSharper.Compiler.AttributeReader
module I = IgnoreSourcePos
module P = FSharpExprPatterns

type VarKind =
    | LocalVar 
    | FuncArg
    | ByRefArg
    | ThisArg
    | InlineVar of (FSharpMemberOrFunctionOrValue * FSharpExpr)
         
let rec getOrigDef (td: FSharpEntity) =
    if td.IsFSharpAbbreviation then getOrigDef td.AbbreviatedType.TypeDefinition else td 

let rec getOrigType (t: FSharpType) =
    if t.IsAbbreviation then getOrigType t.AbbreviatedType else t

let isByRefDef (td: FSharpEntity) =
    // workaround for FCS bug 
    td.IsByRef || td.CompiledName = "byref`2"

/// The default value of the type is not null. False for type parameters, as it is not known.
let hasNonNullDefault (t: FSharpType) =
    let t = getOrigType t
    not t.IsGenericParameter && (
        t.IsStructTupleType || (t.HasTypeDefinition && not (isByRefDef t.TypeDefinition) && t.TypeDefinition.IsValueType)
    )

let isUnit (t: FSharpType) =
    let t = getOrigType t
    if not t.HasTypeDefinition then false else
    let td = t.TypeDefinition
    if td.IsArrayType || isByRefDef td then false
    elif td.IsProvidedAndErased then false
    else td.FullName = "Microsoft.FSharp.Core.Unit" || td.FullName = "System.Void"

let isOption (t: FSharpType) =
    let t = getOrigType t
    t.HasTypeDefinition &&
        let td = t.TypeDefinition
        not td.IsProvidedAndErased &&
        match td.TryFullName with
        | Some "Microsoft.FSharp.Core.FSharpOption`1"
        | Some "Microsoft.FSharp.Core.FSharpValueOption`1" -> true
        | _ -> false

let rec isSeq (t: FSharpType) = 
    let t = getOrigType t
    (
        t.HasTypeDefinition &&
            let td = t.TypeDefinition
            not td.IsProvidedAndErased &&
            td.TryFullName = Some "System.Collections.Generic.IEnumerable`1"
    ) || (
        t.IsGenericParameter && 
            t.GenericParameter.Constraints
            |> Seq.exists (fun c -> c.IsCoercesToConstraint && isSeq c.CoercesToTarget)
    )

let isByRef (t: FSharpType) =
    let t = getOrigType t
    if t.IsGenericParameter then
        false
    else
    if t.IsTupleType || t.IsFunctionType then false else
    t.HasTypeDefinition && isByRefDef t.TypeDefinition

let getFuncArg t =
    let rec get acc (t: FSharpType) =
        // FCS type predicates look through aliases, but GenericArguments belongs to the alias.
        let t = getOrigType t
        if t.IsFunctionType then
            let a = getOrigType t.GenericArguments.[0]
            let r = t.GenericArguments.[1] 
            let i = if a.IsTupleType then a.GenericArguments.Count else 1
            get (i :: acc) r 
        else
            match acc with
            | [] | [1] -> 
                if isByRef t then
                    match t.TypeDefinition.LogicalName with
                    | "byref`2" ->
                        match t.GenericArguments.[1].TypeDefinition.LogicalName with
                        | "Out" -> OutRefArg
                        | "In" -> InRefArg
                        | _ -> NotOptimizedFuncArg
                    | "outref`1" -> OutRefArg
                    | "inref`1" -> InRefArg
                    | _ ->
                        NotOptimizedFuncArg
                else
                    NotOptimizedFuncArg
            | [n] -> TupledFuncArg n
            | _ -> CurriedFuncArg (List.length acc)
    get [] t    

exception ParseError of message: string with
    override this.Message = this.message 

let parsefailf x =
    Printf.kprintf (fun s -> raise <| ParseError s) x

let removeUnitParam (ps: list<Type>) =
    match ps with 
    | [ VoidType ] -> []
    | _ -> ps

let hasCompilationRepresentation (cr: CompilationRepresentationFlags) attrs =
    attrs |> Seq.exists (fun (a: FSharpAttribute) ->
        a.AttributeType.FullName = "Microsoft.FSharp.Core.CompilationRepresentationAttribute"
        && obj.Equals(snd a.ConstructorArguments.[0], int cr)
    )

let getRange (range: FSharp.Compiler.Text.Range) =
    {   
        FileName = range.FileName
        Start = range.StartLine, range.StartColumn + 1
        End = range.EndLine, range.EndColumn + 1
    }

let getSourcePos (x: FSharpExpr) =
    getRange x.Range

let withSourcePos (x: FSharpExpr) (expr: Expression) =
    ExprSourcePos (getSourcePos x, IgnoreExprSourcePos expr)

/// FCS 43.12 gives interpolation fragments their own ranges, starting at `$` or `}`,
/// while a literal fill's range starts with its opening quote.
let isStringLiteralSource (range: FSharp.Compiler.Text.Range) =
    try
        let line = System.IO.File.ReadLines range.FileName |> Seq.item (range.StartLine - 1)
        match line.[range.StartColumn] with
        | '"' -> true
        | '@' -> line.[range.StartColumn + 1] = '"'
        | _ -> false
    with _ -> true

let getDeclaringEntity (x : FSharpMemberOrFunctionOrValue) =
    match x.DeclaringEntity with
    | Some e -> e
    | None -> failwithf "Enclosing entity not found for %s" x.FullName
  
let (|This|_|) v expr =
    match expr, v with
    | I.Var t, Some vv when t = vv -> Some()
    | _ -> None

let (|NestedLambda|_|) x =
    let rec nestedLambda args =
        function
        | P.Lambda(arg, body) -> nestedLambda (arg :: args) body
        | body -> List.rev args, body

    match x with
    | P.Lambda(arg, body) -> nestedLambda [ arg ] body |> Some
    | _ -> None

/// F# adds a field `init@` to classes with a self-reference in the constructor (`type X() as self`) or with static
/// values, for checks that the object is not used before it is initialized
let isInitCheckField (name: string) = name.StartsWith "init@"

/// For `as self` in a constructor, F# creates a reference cell, a local or a field if a member uses it, which it sets to
/// `this` after the base constructor. All uses are translated to `this`, so removes the cell and the `init@` field.
type SelfReferenceTransformer(thisVar: Id) =
    inherit Transformer()

    let mutable selfFields = []

    let isThis expr =
        match expr with
        | I.Var v -> v = thisVar
        | _ -> false

    let isRef (t: Concrete<TypeDefinition>) = t.Entity.Value.FullName = "Microsoft.FSharp.Core.FSharpRef`1"

    /// The type of the object does not match here, as the self-reference is already translated
    let isCellSet expr =
        match expr with
        | I.FieldSet (Some o, t, "contents", v) when isRef t && isThis v ->
            isThis o ||
            match o with
            | I.FieldGet (Some o, _, f) -> isThis o && selfFields |> List.contains f
            | _ -> false
        | _ -> false

    let isInitSet expr =
        match expr with
        | I.FieldSet (Some o, _, f, _) -> isThis o && isInitCheckField f
        | _ -> false

    let hasCellSet expr =
        let mutable found = false
        { new Visitor() with
            override this.VisitFieldSet(o, t, f, v) =
                if isCellSet (FieldSet(o, t, f, v)) then found <- true
                base.VisitFieldSet(o, t, f, v)
        }.VisitExpression expr
        found

    member this.SelfFields = selfFields

    override this.TransformSequential es =
        let es =
            match es with
            | I.FieldSet (Some o, _, f, I.NewRecord (t, _)) :: I.Let (_, I.FieldGet (Some o2, _, f2), body) :: rest
                when isThis o && isThis o2 && f = f2 && isRef t ->
                    selfFields <- f :: selfFields
                    body :: rest
            | _ -> es
        let res =
            es |> List.choose (fun e ->
                if isCellSet e || isInitSet e then None else Some (this.TransformExpression e)
            )
        match res with
        | [ e ] -> e
        | _ -> Sequential res

    override this.TransformLet (var, value, body) =
        match value with
        | I.NewRecord (t, _) when isRef t && hasCellSet body -> this.TransformExpression body
        | _ -> base.TransformLet(var, value, body)

/// `fieldInits` run after the base constructor, and not if another constructor of the type is called
type FixCtorTransformer(typ, btyp, thisVar, thisCtor, fieldInits: Expression list) =
    inherit Transformer()

    let mutable addedChainedCtor = false

    override this.TransformSequential (es) =
        match es with
        | h :: t -> Sequential (this.TransformExpression h :: t)
        | _ -> Undefined

    override this.TransformLet(a, b, c) =
        Let(a, b, this.TransformExpression c)

    override this.TransformConditional(a, b, c) =
        Conditional(a, this.TransformExpression b, this.TransformExpression c)   
        
    override this.TransformLetRec(a, b) =
        LetRec(a, this.TransformExpression b) 

    override this.TransformStatementExpr(a, b) = StatementExpr (a, b)

    override this.TransformCtor (t, c, a) =
        if addedChainedCtor then Ctor (t, c, a) else
        addedChainedCtor <- true
        let isBase = t.Entity <> typ
        let withFieldInits e = if isBase && not (List.isEmpty fieldInits) then Sequential (e :: fieldInits) else e
        let tn = typ.Value.FullName
        if (not isBase || Option.isSome btyp) && not (tn = "System.Object" || tn = "System.Exception") then
            if t.Entity.Value.FullName = "System.Exception" then 
                let args, inner =
                    match a with
                    | [] -> [], None
                    | [_] -> a, None
                    | [msg; inner] -> [msg], Some inner 
                    | _ -> failwith "Too many arguments for Error"
                Sequential [
                    yield Appl(Base, args, NonPure, None)
                    match inner with
                    | Some i ->
                        yield ItemSet(Cast(TSType.Any, JSThis), Value (String "inner"), i)
                    | None -> ()
                    yield! fieldInits
                ]
            else
                if not isBase && thisCtor = c then
                    failwith <| sprintf "Self referencing constructor in %s" t.Entity.Value.FullName
                else
                    ChainedCtor(isBase, t, c, a) |> withFieldInits
        else withFieldInits JSThis

    member this.Fix(expr) = 
        let res = this.TransformExpression(expr)
        match btyp with
        | Some b when not addedChainedCtor -> 
            Sequential [ yield ChainedCtor(true, b, ConstructorInfo.Default(), []); yield! fieldInits; yield res ]
        | None when not addedChainedCtor && not (List.isEmpty fieldInits) ->
            Sequential (fieldInits @ [ res ])
        | _ -> res

let fixCtor (thisTyp: TypeDefinition) baseTyp thisVar c fieldInits expr =
    let expr, cgenFieldNames =
        match thisVar with
        | Some thisVar -> 
            let tr = SelfReferenceTransformer(thisVar)
            let expr = tr.TransformExpression(expr)
            expr, tr.SelfFields
        | None -> expr, []
    FixCtorTransformer(thisTyp, baseTyp, thisVar, c, fieldInits).Fix(expr), cgenFieldNames

module Definitions =
    let List =
        TypeDefinition {
            Assembly = "FSharp.Core"
            FullName = "Microsoft.FSharp.Collections.FSharpList`1"  
        }

    let ListModule =
        TypeDefinition {
            Assembly = "FSharp.Core"
            FullName = "Microsoft.FSharp.Collections.ListModule"
        }

    let ListOfArray =
        Method {
            MethodName = "OfArray"
            Parameters = [ ArrayType (TypeParameter 0, 1) ]
            ReturnType = GenericType List [ TypeParameter 0 ]
            Generics = 1      
        }

    let Array =
        TypeDefinition {
            Assembly = "netstandard"
            FullName = "System.Array"
        }

    let ArrayLength =
        Method {
            MethodName = "get_Length"
            Parameters = []
            ReturnType = NonGenericType Definitions.Int
            Generics = 0        
        }

    let Operators =
        TypeDefinition {
            Assembly = "FSharp.Core"
            FullName = "Microsoft.FSharp.Core.Operators"
        }

    let IntrinsicFunctions =
        TypeDefinition {
            Assembly = "FSharp.Core"
            FullName = "Microsoft.FSharp.Core.LanguagePrimitives+IntrinsicFunctions"
        }

    let CheckThis =
        Method {
            MethodName = "CheckThis"
            Parameters = [ TypeParameter 0 ]
            ReturnType = TypeParameter 0
            Generics = 1      
        }
    
type MatchValueVisitor(okToInline: int[]) =
    inherit Visitor()

    override this.VisitMatchSuccess(i, _) =
        let ok = okToInline.[i] 
        if ok >= 0 then
            okToInline.[i] <- okToInline.[i] + 1               

type MatchValueTransformer(c, twoCase) =
    inherit Transformer()

    override this.TransformMatchSuccess(index, results) =
        let resVal = 
            if twoCase then
                Value (Bool (index = 0))
            else
                Value (Int index)
        match results with
        | [] -> resVal
        | [ capt ] -> Sequential [ VarSet (c, capt); resVal ] 
        | _ -> Sequential [ VarSet (c, NewArray results); resVal ] 

type InlineMatchValueTransformer(cases : (Id list * Expression) list) =
    inherit Transformer()

    let cases = Array.ofList cases

    override this.TransformMatchSuccess(index, results) =
        let captures, body = cases.[index]    
        body |> List.foldBack (fun (c, r) body -> Let (c, r, body)) (List.zip captures results)

let rec IgnoreCoerce expr =
    match expr with
    | ExprSourcePos(_, e) -> IgnoreCoerce e
    | Coerce(e, _, _) -> IgnoreCoerce e
    | _ -> expr

let removeListOfArray (argType: FSharpType) (expr: Expression) =
    if isSeq argType then
        match IgnoreCoerce expr with
        | Call (None, td, meth, [ NewArray _ as arr ]) 
            when td.Entity = Definitions.ListModule && meth.Entity = Definitions.ListOfArray  ->
                arr
        | NewUnionCase(td, "Empty", []) when td.Entity = Definitions.List ->
            NewArray []
        | _ -> expr
    else expr

let getQualifiedName (typ: FSharpEntity) =
    typ.QualifiedName
    |> Option.map (fun n -> n.Split([|','|]).[0])
    |> Option.defaultValue ""

/// Indexes of type parameters by name. Names can repeat: in a signature file, `seq<#seq<'a>> -> 'a` gives a function two
/// type parameters called `a`. These are found by the parameter itself.
module TypeParameters =
    /// marks a name that belongs to more than one parameter
    [<Literal>]
    let private Repeated = -1

    let private key (p: FSharpGenericParameter) = p.Name + "#" + string (p.GetHashCode())

    let ofSeq (tparams: seq<FSharpGenericParameter>) : Map<string, int> =
        let tparams = Array.ofSeq tparams
        let byName = tparams |> Seq.mapi (fun i p -> p.Name, i) |> Map.ofSeq
        if byName.Count = tparams.Length then byName else
        let repeated = tparams |> Array.countBy (fun p -> p.Name) |> Array.filter (fun (_, c) -> c > 1) |> Array.map fst
        let byKey = tparams |> Array.mapi (fun i p -> key p, i)
        (byName, repeated)
        ||> Array.fold (fun m n -> m |> Map.add (n + "#") byName[n] |> Map.add n Repeated)
        |> fun m -> (m, byKey) ||> Array.fold (fun m (k, i) -> m |> Map.add k i)

    let tryFind (p: FSharpGenericParameter) (tparams: Map<string, int>) =
        match tparams.TryFind p.Name with
        | Some Repeated ->
            match tparams.TryFind (key p) with
            | None -> tparams.TryFind (p.Name + "#")
            | i -> i
        | i -> i

type SymbolReader(comp : WebSharper.Compiler.Compilation) as self =

    let readSimpleName (a: FSharpAssembly) typeFullName =
        if Option.isNone a.FileName then // currently compiled assembly
            comp.AssemblyName
        else
            match AssemblyConventions.StandardAssemblyNameForTypeNamed typeFullName with
            | Some n -> n
            | None -> a.SimpleName

    let attrReader =
        { new A.AttributeReader<FSharpAttribute>() with
            override this.GetAssemblyName attr =
                readSimpleName attr.AttributeType.Assembly (getQualifiedName attr.AttributeType)
            override this.GetName attr = attr.AttributeType.LogicalName
            override this.GetCtorArgs attr = attr.ConstructorArguments |> Seq.map snd |> Array.ofSeq
            override this.GetNamedArgs attr = attr.NamedArguments |> Seq.map (fun (_, n, _, v) -> n, v) |> Array.ofSeq
            override this.GetTypeDef o = (self.ReadType Map.empty (o :?> FSharpType) : Type).TypeDefinition
            override this.GetAttributeRedirections attr = attr.AttributeType.Attributes |> Array.ofSeq
        }

    member this.ResolveAnonRecord (d: FSharpAnonRecordTypeDetails) =
        let asmName = readSimpleName d.Assembly d.CompiledName
        
        TypeDefinition {
            Assembly = asmName
            FullName = d.CompiledName
        }

    member this.ReadTypeDefinition (td: FSharpEntity) =
        if td.IsArrayType then
            TypeDefinition {
                Assembly = "netstandard"
                FullName = "System.Array`1"
            }
        else
        let td = getOrigDef td
        let fullName =
            if td.IsProvidedAndErased then td.LogicalName else
            getQualifiedName td
        let res =
            {
                Assembly = comp.FindProxiedAssembly(readSimpleName td.Assembly fullName)
                FullName = fullName
            }
        // TODO: more measure types
        match res.Assembly with
        | "FSharp.Core" ->
            match res.FullName with
            | "Microsoft.FSharp.Core.byte`1" -> 
                { Assembly = "netstandard"; FullName = "System.Byte" }   
            | "Microsoft.FSharp.Core.syte`1" -> 
                { Assembly = "netstandard"; FullName = "System.SByte" }   
            | "Microsoft.FSharp.Core.int16`1" -> 
                { Assembly = "netstandard"; FullName = "System.Int16" }   
            | "Microsoft.FSharp.Core.int`1" -> 
                { Assembly = "netstandard"; FullName = "System.Int32" }   
            | "Microsoft.FSharp.Core.uint16`1" ->
                { Assembly = "netstandard"; FullName = "System.UInt16" }   
            | "Microsoft.FSharp.Core.uint32`1" -> 
                { Assembly = "netstandard"; FullName = "System.UInt32" }   
            | "Microsoft.FSharp.Core.decimal`1" -> 
                { Assembly = "netstandard"; FullName = "System.Decimal" }   
            | "Microsoft.FSharp.Core.int64`1" -> 
                { Assembly = "netstandard"; FullName = "System.Int64" }   
            | "Microsoft.FSharp.Core.uint64`1" -> 
                { Assembly = "netstandard"; FullName = "System.UInt64" }   
            | "Microsoft.FSharp.Core.float32`1" ->
                { Assembly = "netstandard"; FullName = "System.Single" }   
            | "Microsoft.FSharp.Core.float`1" ->
                { Assembly = "netstandard"; FullName = "System.Double" }   
            | _ -> res
        | _ -> res
        |> fun x -> TypeDefinition x |> comp.FindProxied

    member this.ReadTypeSt markStaticTP (tparams: Map<string, int>) (t: FSharpType) =
        let t = getOrigType t
        if t.IsGenericParameter then
                match tparams |> TypeParameters.tryFind t.GenericParameter with
                | Some i -> 
                    if markStaticTP && t.GenericParameter.IsSolveAtCompileTime then StaticTypeParameter i else TypeParameter i
                | _ ->
                    LocalTypeParameter t.GenericParameter.Name
        else
        let getFunc() =
            match t.GenericArguments |> Seq.map (this.ReadTypeSt markStaticTP tparams) |> List.ofSeq with
            | [a; r] -> FSharpFuncType(a, r)
            | _ -> failwith "impossible: FSharpFunc must have 2 type parameters"
        let getTupleType isStruct =
            let tts = t.GenericArguments |> Seq.map (this.ReadTypeSt markStaticTP tparams) |> List.ofSeq
            TupleType(tts, isStruct)
        if t.IsStructTupleType then
            getTupleType true
        elif t.IsTupleType then
            getTupleType false
        elif t.IsFunctionType then
            getFunc()
        elif t.IsAnonRecordType then
            let d = t.AnonRecordTypeDetails
            let def = this.ResolveAnonRecord(d)
            if not (comp.HasCustomTypeInfo def) then
                let info =
                    d.SortedFieldNames
                    |> List.ofArray
                    |> M.FSharpAnonRecordInfo
                comp.AddCustomType(def, info)
            GenericType def (t.GenericArguments |> Seq.map (this.ReadTypeSt markStaticTP tparams) |> List.ofSeq)
        else
        // measure type parameters do not have a TypeDefinition
        // reusing LocalTypeParameter case as it is also fully erased
        if not t.HasTypeDefinition then LocalTypeParameter t.GenericParameter.Name else
        let td = t.TypeDefinition
        if td.IsArrayType then
            ArrayType(this.ReadTypeSt markStaticTP tparams t.GenericArguments.[0], td.ArrayRank)
        elif isByRefDef td then
            ByRefType(this.ReadTypeSt markStaticTP tparams t.GenericArguments.[0])
        else
            let fn = 
                if td.IsProvidedAndErased then td.LogicalName else
                try
                    td.FullName
                with _ -> failwithf "No FullName: LogicalName '%s', CompiledName '%s'" td.LogicalName td.CompiledName 
            if fn.StartsWith "System.Tuple" then
                getTupleType false
            elif fn.StartsWith "System.ValueTuple" then
                getTupleType true
            elif fn = "Microsoft.FSharp.Core.FSharpFunc`2" then
                getFunc()
            elif fn = "Microsoft.FSharp.Core.Unit" || fn = "System.Void" then
                VoidType
            else
                let td = this.ReadTypeDefinition td
                // erase Measure parameters
                match td.Value.FullName with
                | "System.Byte" 
                | "System.SByte"            
                | "System.Int16" 
                | "System.Int32" 
                | "System.UInt16" 
                | "System.UInt32" 
                | "System.Decimal"
                | "System.Int64" 
                | "System.UInt64" 
                | "System.Single" 
                | "System.Double" -> NonGenericType td
                | _ ->
                    GenericType td (t.GenericArguments |> Seq.map (this.ReadTypeSt markStaticTP tparams) |> List.ofSeq)

    member this.ReadType tparams t = (this.ReadTypeSt false tparams t).Normalize()

    member this.ReadAbstractSlot tparams (x: FSharpAbstractSignature) : Method =
        let tparams =
            Seq.append 
                (Map.toSeq tparams)
                (x.DeclaringTypeGenericParameters |> Seq.mapi (fun i p -> p.Name, i)) 
            |> Map.ofSeq
        Method {
            MethodName = x.Name
            Parameters = x.AbstractArguments |> Seq.concat |> Seq.map (fun p -> this.ReadType tparams p.Type) |> List.ofSeq |> removeUnitParam
            ReturnType = this.ReadType tparams x.AbstractReturnType
            Generics   = x.MethodGenericParameters.Count
        } 

    member this.ReadMember (x : FSharpMemberOrFunctionOrValue, ?cls: FSharpEntity) : Member =
        let name = x.CompiledName

        if name = ".cctor" then Member.StaticConstructor else

        let declEnt = cls |> Option.defaultWith (fun () -> getDeclaringEntity x)

        // the type parameters of the declaring type can be repeated on the member
        let ownTParams =
            let declNames = declEnt.GenericParameters |> Seq.map (fun p -> p.Name) |> Set.ofSeq
            x.GenericParameters |> Seq.filter (fun p -> not (declNames.Contains p.Name)) |> Array.ofSeq

        let tparams = Seq.append declEnt.GenericParameters ownTParams |> TypeParameters.ofSeq

        let getPars() =
            let ps =  
                x.CurriedParameterGroups |> Seq.concat |> Seq.map (fun p -> this.ReadType tparams p.Type) |> List.ofSeq |> removeUnitParam  
            if x.IsInstanceMember && not x.IsInstanceMemberInCompiledCode then
                let extOn = x.ApparentEnclosingEntity.Value
                GenericType (this.ReadTypeDefinition extOn) 
                    (List.init extOn.GenericParameters.Count (fun i -> TypeParameter i)) :: ps
            else ps
            //if x.IsExtensionMember then
            //    this.ReadType tparams x.ApparentEnclosingType :: ps
            //else 
            //    ps

        if name = ".ctor" || name = "CtorProxy" then
            Member.Constructor <| Constructor {
                CtorParameters = getPars()
            }  
        else
            if x.IsOverrideOrExplicitInterfaceImplementation then
                let s = 
                    match x.ImplementedAbstractSignatures |> Seq.tryHead with
                    | Some s -> s
                    | _ -> failwithf "Failed to read abstract signature of %s" x.FullName

                let iTparams = 
                    Seq.append s.DeclaringTypeGenericParameters s.MethodGenericParameters
                    |> Seq.distinctBy (fun p -> p.Name)
                    |> Seq.mapi (fun i p -> p.Name, i) |> Map.ofSeq
            
                let i = this.ReadTypeDefinition s.DeclaringType.TypeDefinition

                let meth = this.ReadAbstractSlot iTparams s

                if x.IsExplicitInterfaceImplementation then
                    Member.Implementation(i, meth)    
                else
                    Member.Override(i, meth)    
            else 
        
                Member.Method(
                    x.IsInstanceMemberInCompiledCode,
                    Method {
                        MethodName = name
                        Parameters = getPars()
                        ReturnType = this.ReadType tparams x.ReturnParameter.Type
                        Generics   = ownTParams.Length
                    } 
                )
        |> comp.ResolveProxySignature

    member this.ReadAndRegisterTypeDefinition (comp: Compilation) (td: FSharpEntity) =
        let res = this.ReadTypeDefinition td

        if td.IsDelegate then 
            if not (comp.HasCustomTypeInfo res) then
                let tparams = 
                    td.GenericParameters
                    |> Seq.mapi (fun i p -> p.Name, i) |> Map.ofSeq
                let info =
                    // todo: Optional and DefaultValue attributes on F# delegate arguments
                    try 
                        let sign = td.FSharpDelegateSignature
                        M.DelegateInfo {
                            DelegateArgs =
                                sign.DelegateArguments |> Seq.map (fun (_, a) -> this.ReadType tparams a, None) |> List.ofSeq
                            ReturnType = this.ReadType tparams sign.DelegateReturnType
                        }
                    with _ ->
                        let inv = td.MembersFunctionsAndValues |> Seq.find(fun m -> m.CompiledName = "Invoke")
                        M.DelegateInfo {
                            DelegateArgs =
                                inv.CurriedParameterGroups |> Seq.concat |> Seq.map (fun p -> this.ReadType tparams p.Type, None) |> List.ofSeq
                            ReturnType = this.ReadType tparams inv.ReturnParameter.Type
                        }
                comp.AddCustomType(res, info)
        res
    
    member this.AttributeReader = attrReader

type Environment =
    {
        ScopeIds : list<FSharpMemberOrFunctionOrValue * Id * VarKind>
        mutable This : option<Id>
        TParams : Map<string, int>
        FreeVars : ResizeArray<FSharpMemberOrFunctionOrValue * Id * VarKind>
        Exception : option<Id>
        Compilation : Compilation
        SymbolReader : SymbolReader
        RecMembers : Dictionary<FSharpMemberOrFunctionOrValue, Id * FSharpExpr>
        mutable RecMemberUsed : option<Id * FSharpExpr>
        Witnesses : list<string * bool * list<FSharpType> * Expression>
        InlineTypeArgs : list<string * FSharpType>
    }
    static member New(vars, isCtor, tparams, comp, sr, rm) = 
        { 
            ScopeIds = vars |> Seq.map (fun (i, (v, k)) -> i, v, k) |> List.ofSeq 
            This = 
                vars 
                |> Seq.tryPick (function (_, (i, ThisArg)) -> Some i | _ -> None) 
                |> Option.orElseWith (fun () -> if isCtor then Some (Id.NewThis()) else None)
            TParams = TypeParameters.ofSeq tparams
            FreeVars = ResizeArray()
            Exception = None
            Compilation = comp
            SymbolReader = sr 
            RecMembers = rm
            RecMemberUsed = None
            Witnesses = []
            InlineTypeArgs = []
        }

    member this.WithVar(i: Id, v: FSharpMemberOrFunctionOrValue, ?k) =
        { this with ScopeIds = (v, i, defaultArg k LocalVar) :: this.ScopeIds }

    member this.WithThis(i: Id) =
        { this with This = Some i }

    member this.WithException (i: Id, v: FSharpMemberOrFunctionOrValue) =
        { this with 
            ScopeIds = (v, i, LocalVar) :: this.ScopeIds
            Exception = Some i }

    member this.LookupVar (v: FSharpMemberOrFunctionOrValue) =
        let isMatch (sv, i, k) = if sv = v then Some (i, k) else None
        match this.ScopeIds |> List.tryPick isMatch with
        | Some var -> var
        | None ->
            match this.FreeVars |> Seq.tryPick isMatch with
            | Some var -> var
            | None ->
                match this.RecMembers.TryGetValue v with
                | true, ((id, _) as rm) -> 
                    this.RecMemberUsed <- Some rm
                    id, VarKind.LocalVar
                | _ ->
                    let id = namedId (Some this) false v
                    let kind = VarKind.FuncArg
                    this.FreeVars.Add((v, id, kind))
                    id, kind

    member this.ThisVar =
        match this.This with
        | Some t -> Var t
        | None -> failwith "'this' identifier not found"
            
let newId() = Id.New(mut = false)
let namedId (env: option<Environment>) isOpt (i: FSharpMemberOrFunctionOrValue) =
    let typ = env |> Option.bind (fun env -> i.FullTypeSafe |> Option.map (env.SymbolReader.ReadType env.TParams))
    if i.IsCompilerGenerated then
        let n = i.DisplayName.TrimStart('(', ' ', '_', '@')
        if n.Length > 0 then
            Id.New(n.Substring(0, 1), i.IsMutable, opt = isOpt, ?typ = typ)
        else
            Id.New(mut = i.IsMutable, opt = isOpt, ?typ = typ)
    elif i.IsActivePattern then
        Id.New(i.DisplayName.Split('|').[1], i.IsMutable, ?typ = typ)
    else
        let n = i.DisplayName
        if n = "( builder@ )" then Id.New("b", i.IsMutable, opt = isOpt, ?typ = typ)
        else Id.New(n, i.IsMutable, opt = isOpt, ?typ = typ) 

let rec (|CompGenClosure|_|) (expr: FSharpExpr) =
    match expr with 
    | P.Let((clo1, value, _), P.Lambda (x1, (P.Application(P.Value clo2, _, [P.Value x2]) | CompGenClosure(P.Application(P.Value clo2, _, [P.Value x2]))))) 
        when clo1.IsCompilerGenerated && clo1 = clo2 && x1 = x2 ->
            Some value
    | _ -> None

let (|CompGenLambda|_|) n (expr: FSharpExpr) =
    let rec get acc n expr =
        if n = 0 then Some (List.rev acc, expr) else
        match expr with    
        | P.Lambda(id, body) when id.IsCompilerGenerated ->
            get (id :: acc) (n - 1) body
        | _ -> None 
    get [] n expr

/// A struct record with a field that can be set in place: its values are copied like in .NET
let isMutableStruct (t: FSharpType) =
    let t = getOrigType t
    t.HasTypeDefinition && (
        let td = t.TypeDefinition
        td.IsFSharpRecord && td.IsValueType && td.FSharpFields |> Seq.exists (fun f -> f.IsMutable)
    )

/// What a `for x in xs do` loop goes through
type private ForEachSource =
    /// An array, or a sequence that is enumerated as an `IEnumerable<T>`
    | ForEachItems of FSharpExpr
    /// The expression creating the enumerator, and the variable holding the collection if there is one
    | ForEachEnumerator of option<FSharpMemberOrFunctionOrValue * FSharpExpr> * FSharpExpr

/// The F# compiler gives `for x in xs do` as a loop over the indexes of an array, or over the enumerator of any
/// other sequence, using variables with fixed names. The source is in a variable, unless it is a plain value.
let private (|ForEachLoop|_|) (expr: FSharpExpr) =
    let isGenerated name (v: FSharpMemberOrFunctionOrValue) = v.IsCompilerGenerated && v.LogicalName = name
    // a mutable struct is copied to the loop variable
    let isPlainItem (item: FSharpMemberOrFunctionOrValue) = not (isByRef item.FullType || isMutableStruct item.FullType)
    let (|ArrayLoop|_|) e =
        match e with
        | P.FastIntegerForLoop(_, _, P.Lambda(idx, P.Let((item, getItem, _), body)), true, _, _)
            when isGenerated "idx" idx && isPlainItem item -> Some (getItem, item, body)
        | _ -> None
    let (|EnumeratorLoop|_|) e =
        match e with
        | P.Let((enumerator, getEnumerator, _),
                P.TryFinally(P.WhileLoop(_, P.Let((item, P.Call(_, current, _, _, _), _), body), _), _, _, _))
            when isGenerated "enumerator" enumerator && isPlainItem item && current.CompiledName = "get_Current" ->
            Some (getEnumerator, item, body)
        | _ -> None
    let enumeratorSource (source: option<FSharpMemberOrFunctionOrValue * FSharpExpr>) getEnumerator =
        match getEnumerator with
        | P.Call(Some this, m, _, _, []) ->
            let items () = source |> Option.map snd |> Option.defaultValue this |> ForEachItems |> Some
            match m.DeclaringEntity |> Option.bind (fun e -> e.TryFullName) with
            | Some ("System.Collections.Generic.IEnumerable`1" | "System.String") -> items ()
            // checks that the collection is not modified in the loop
            | Some "System.Collections.Generic.List`1" -> Some (ForEachEnumerator (source, getEnumerator))
            | Some n when n.StartsWith "System.Collections.Generic." || n.StartsWith "System.Collections.ObjectModel." -> items ()
            | _ -> None
        | _ -> None
    match expr with
    | P.Let((arr, src, _), ArrayLoop(_, item, body)) when isGenerated "arr" arr ->
        Some (ForEachItems src, item, body)
    | ArrayLoop(P.Call(None, _, _, _, [ src; P.Value idx ]), item, body) when isGenerated "idx" idx ->
        Some (ForEachItems src, item, body)
    | P.Let((seq, src, _), EnumeratorLoop(getEnumerator, item, body)) when isGenerated "inputSequence" seq ->
        enumeratorSource (Some (seq, src)) getEnumerator |> Option.map (fun s -> s, item, body)
    | EnumeratorLoop(getEnumerator, item, body) ->
        enumeratorSource None getEnumerator |> Option.map (fun s -> s, item, body)
    | _ -> None

/// Reads a value that may be changed in place later through where it is stored. For calls this is not known,
/// `xs.[0]`, `r.Value` and generic functions can return a stored value.
let private readsStoredValue (env: Environment) (expr: FSharpExpr) =
    match expr with
    | P.Value v ->
        v.IsMutable || v.IsMemberThisValue || isByRef v.FullType
        || (match env.LookupVar v with _, (ByRefArg | ThisArg) -> true | _ -> false)
    | P.FSharpFieldGet (_, _, field) -> field.IsMutable
    | P.ThisValue _
    | P.CallWithWitnesses _
    | P.Application _
    | P.TraitCall _
    | P.ILAsm _ -> true
    | _ -> false

/// The translated value is not shared: it is new, or already copied when read
let rec private isUnsharedValue env (expr: FSharpExpr) =
    match expr with
    | P.NewRecord _
    | P.DefaultValue _ -> true
    | P.Let (_, body)
    | P.LetRec (_, body)
    | P.Sequential (_, body) -> isUnsharedBody body
    | P.IfThenElse (_, a, b) -> isUnsharedBody a && isUnsharedBody b
    | _ -> readsStoredValue env expr

/// As isUnsharedValue, where variables declared in the expression are not in the environment
and private isUnsharedBody (expr: FSharpExpr) =
    match expr with
    | P.NewRecord _
    | P.DefaultValue _ -> true
    | P.Let (_, body)
    | P.LetRec (_, body)
    | P.Sequential (_, body) -> isUnsharedBody body
    | P.IfThenElse (_, a, b) -> isUnsharedBody a && isUnsharedBody b
    | P.Value v -> v.IsMutable
    | _ -> false

/// Copies a value of a mutable struct type, with the mutable structs in its fields that can be set in place
let rec private copyStruct (env: Environment) (t: FSharpType) (e: Expression) =
    let t = getOrigType t
    let td = t.TypeDefinition
    let typeArgs = Seq.zip td.GenericParameters t.GenericArguments |> List.ofSeq
    let nested =
        td.FSharpFields |> Seq.filter (fun f -> f.IsMutable) |> Seq.map (fun f ->
            f.Name, if List.isEmpty typeArgs then f.FieldType else f.FieldType.Instantiate typeArgs
        )
        |> Seq.filter (snd >> isMutableStruct) |> List.ofSeq
    match nested, env.SymbolReader.ReadType env.TParams t with
    | _ :: _, ConcreteType ct ->
        let v = newId()
        Let (v, JSRuntime.Clone e,
            // a default value made in generic code is null
            Var v ^&& Sequential [
                for name, ft in nested ->
                    FieldSet(Some (Var v), ct, name, copyStruct env ft (FieldGet(Some (Var v), ct, name)))
                yield Var v
            ]
        )
    | _ -> JSRuntime.Clone e

let private arrayModules =
    HashSet [
        "Microsoft.FSharp.Collections.ArrayModule"
        "Microsoft.FSharp.Collections.Array2DModule"
        "Microsoft.FSharp.Core.LanguagePrimitives+IntrinsicFunctions"
        "Microsoft.FSharp.Core.Operators+OperatorIntrinsics"
    ]

/// The array or list of mutable structs made by a library function shares its items with the source, or with each other
/// (`Array.copy`, `Array.create`): copies the items, as they can be changed in place in an array
let private copyStructItems (env: Environment) (td: TypeDefinition) (meth: FSharpMemberOrFunctionOrValue) (arguments: FSharpExpr list) (t: FSharpType) (call: Expression) =
    let fromLibrary =
        match td.Value.FullName, meth.CompiledName with
        | "Microsoft.FSharp.Collections.SeqModule", ("ToArray" | "ToList")
        | "Microsoft.FSharp.Collections.ListModule", ("ToArray" | "OfArray" | "OfSeq")
        | "System.Collections.Generic.List`1", "ToArray" -> true
        | n, _ -> arrayModules.Contains n
    if not fromLibrary then call else
    let t = getOrigType t
    if not t.HasTypeDefinition || t.GenericArguments.Count <> 1 || not (isMutableStruct t.GenericArguments[0]) then call else
    let rec givesNewValue f =
        match f with
        | P.Lambda (_, (P.Lambda _ as body)) -> givesNewValue body
        | P.Lambda (_, body) -> isMutableStruct body.Type && isUnsharedBody body
        | _ -> false
    let a, b = TypeParameter 0, TypeParameter 1
    let moduleName, coll =
        if t.TypeDefinition.IsArrayType then
            if t.TypeDefinition.ArrayRank = 1 then Some "ArrayModule", fun t -> ArrayType(t, 1)
            elif t.TypeDefinition.ArrayRank = 2 then Some "Array2DModule", fun t -> ArrayType(t, 2)
            else None, id
        elif t.TypeDefinition.CompiledName = "FSharpList`1" then Some "ListModule", fun t -> GenericType Definitions.List [ t ]
        else None, id
    match moduleName with
    // the items come from the function: `Array.init 3 (fun i -> { V = i })`
    | Some _ when arguments |> List.exists givesNewValue -> call
    | Some m ->
        let itemType = t.GenericArguments[0]
        let trItemType = env.SymbolReader.ReadType env.TParams itemType
        let map =
            Method {
                MethodName = "Map"
                Parameters = [ FSharpFuncType (a, b); coll a ]
                ReturnType = coll b
                Generics = 2
            }
        let x = newId()
        Call(None, NonGeneric (TypeDefinition { Assembly = "FSharp.Core"; FullName = "Microsoft.FSharp.Collections." + m }),
            Generic map [ trItemType; trItemType ],
            [ Lambda([ x ], Some trItemType, copyStruct env itemType (Var x)); call ])
    | None -> call

/// Equality, comparison and conversion operators only read their arguments
let private onlyReadsArguments (td: TypeDefinition) (meth: FSharpMemberOrFunctionOrValue) =
    td.Value.FullName = "Microsoft.FSharp.Core.Operators" &&
        match meth.CompiledName with
        | "op_Equality" | "op_Inequality" | "op_LessThan" | "op_LessThanOrEqual" | "op_GreaterThan" | "op_GreaterThanOrEqual"
        | "Compare" | "Hash" | "ToString" | "Ignore" -> true
        | _ -> false

/// Translates an expression. A mutable struct read from where it can be changed in place is copied.
let rec transformExpression (env: Environment) (expr: FSharpExpr) =
    let res = transformWithoutCopy env expr
    if readsStoredValue env expr && isMutableStruct expr.Type then copyStruct env expr.Type res else res

/// Translates a value that is stored where it can be changed in place: a mutable struct must not be shared
and transformStored (env: Environment) (expr: FSharpExpr) =
    let res = transformExpression env expr
    if isMutableStruct expr.Type && not (isUnsharedValue env expr) then copyStruct env expr.Type res else res

/// Translates an expression whose value is only used for a member access, or to get its address
and transformWithoutCopy (env: Environment) (expr: FSharpExpr) =
    let inline tr x = transformExpression env x
    let inline trStored x = transformStored env x
    let inline trObj x = transformWithoutCopy env x
    /// The object of a member access: the value that a byref refers to
    let trTarget x =
        match x with
        | P.Value v ->
            match env.LookupVar v with
            | r, ByRefArg -> GetRef (Var r)
            | _ -> trObj x
        | _ -> trObj x
    let sr = env.SymbolReader
    try
        match expr with
        | P.Application(P.Value var, types, args) when (match env.LookupVar var with _, InlineVar _ -> true | _ -> false) ->
            match env.LookupVar var with
            | _, InlineVar (inlineId, inl) ->
                let typArgNames = inlineId.GenericParameters |> Seq.map (fun p -> p.Name) |> List.ofSeq
                let env = { env with InlineTypeArgs = List.zip typArgNames types }   
                let trFunc = transformExpression env inl
                let trArgs = args |> List.map (fun a -> isUnit a.Type, tr a)
                curriedApplication trFunc trArgs
            | _ -> failwithf "Only functions should be marked inline"
        | P.Value(var) ->                
            let t = var.FullType
            if isUnit t then
                Undefined
            else
                let v, k = env.LookupVar var
                match k with
                | LocalVar 
                | FuncArg 
                | ThisArg -> Var v
                | ByRefArg -> 
                    let t = getOrigType expr.Type
                    if t.HasTypeDefinition && isByRefDef t.TypeDefinition then Var v else GetRef (Var v)
                | InlineVar (_, e) -> tr e
        | P.Lambda _ ->
            let rec loop acc = function
                | P.Lambda (var, body) -> loop (var :: acc) body
                | body -> (List.rev acc, body)
            
            let lam vars typ body isUnitReturn =
                if isUnitReturn then
                    Function(vars, None, None, ExprStatement body)
                else
                    Lambda(vars, typ, body)   
            match loop [] expr with
            | [arg], body ->
                if isUnit arg.FullType then 
                    lam [] (Some (sr.ReadType env.TParams body.Type)) (tr body) (isUnit body.Type)
                else 
                    let t = arg.FullType
                    let v = namedId (Some env) (isUnit t) arg
                    let env = env.WithVar(v, arg)
                    lam [v] (Some (sr.ReadType env.TParams body.Type)) (body |> transformExpression env) (isUnit body.Type)
            | args, body ->
                let vars, env =
                    (env, args) ||> List.mapFold (fun env arg ->
                        let t = arg.FullType
                        let v = namedId (Some env) (isUnit t) arg
                        v, env.WithVar(v, arg)
                    ) 
                let trBody = body |> transformExpression env
                trBody |> List.foldBack (fun v e ->
                    let typ =
                        if obj.ReferenceEquals(trBody, e)
                        then Some (sr.ReadType env.TParams body.Type)
                        else None
                    lam [v] typ e false
                ) vars
        | P.Application(func, types, args) ->
            let compGenCurriedAppl (env: Environment) ids body =
                let vars, env =
                    (env, ids) ||> List.mapFold (fun env arg ->
                        let v = namedId (Some env) false arg
                        v, env.WithVar(v, arg)
                    ) 
                let inline tr x = transformExpression env x
                let trArg x = tr x |> removeListOfArray x.Type
                List.foldBack2 (fun i v b -> Let(i, trArg v, b)) vars args (tr body)
            let trArg x = tr x |> removeListOfArray x.Type
            match func with
            | P.Let((o, objectArg, _), CompGenLambda args.Length (ids, body)) ->
                let ov = namedId (Some env) false o
                Let(ov, tr objectArg, compGenCurriedAppl (env.WithVar(ov, o)) ids body)    
            | CompGenLambda args.Length (ids, body) ->
                compGenCurriedAppl env ids body   
            | _ ->
            match IgnoreExprSourcePos (tr func) with
            | CallNeedingMoreArgs(thisObj, td, m, ca) ->
                let moreArgs =
                    match args with
                    | [a] when isUnit a.Type ->
                        // the method has no unit parameter
                        match IgnoreExprSourcePos (trArg a) with
                        | Undefined | Value Null -> []
                        | ta -> [ta]
                    | _ -> args |> List.map trArg
                Call(thisObj, td, m, ca @ moreArgs)
            | trFunc ->
                match args with
                | [a] when isUnit a.Type ->
                    applyUnitArg trFunc (trArg a)
                | _ ->
                    let trArgs = args |> List.map (fun a -> isUnit a.Type, trArg a)
                    curriedApplication trFunc trArgs
        // eliminating unneeded compiler-generated closures
        | CompGenClosure value ->
            tr value
        // a fix around struct record copying
        | P.Let((id, P.AddressOf value, _), body) when id.IsCompilerGenerated &&
                (id.LogicalName = "inputRecord" || id.LogicalName = "spreadSrc") ->
            let i = namedId (Some env) false id
            let trValue = trObj value
            let env = env.WithVar(i, id, LocalVar)
            let inline tr x = transformExpression env x
            Let (i, trValue, tr body)
        | ForEachLoop (source, item, body) ->
            let source =
                match source with
                | ForEachItems src ->
                    match tr src, sr.ReadType env.TParams src.Type with
                    | s, ArrayType (_, 1) -> s
                    | s, _ -> SeqGenerators.forOfSource s
                | ForEachEnumerator (None, getEnumerator) ->
                    SeqGenerators.forOfSource (tr getEnumerator)
                | ForEachEnumerator (Some (seq, src), getEnumerator) ->
                    let s = namedId (Some env) false seq
                    Let (s, tr src, transformExpression (env.WithVar(s, seq, LocalVar)) getEnumerator)
                    |> SeqGenerators.forOfSource
            let i = namedId (Some env) false item
            let body = transformExpression (env.WithVar(i, item, LocalVar)) body
            ForOf (i, source, ExprStatement body, false) |> IgnoredStatementExpr
        | P.Let((id, value, _), body) ->
            let i = namedId (Some env) false id
            if id.InlineAnnotation = FSharpInlineAnnotation.AlwaysInline then
                let env = env.WithVar(i, id, InlineVar (id, value))                
                transformExpression env body
            else    
                let trValue = if id.IsMutable then trStored value else tr value
                let env = env.WithVar(i, id, if isByRef id.FullType then ByRefArg else LocalVar)
                let inline tr x = transformExpression env x
                if id.IsMutable then
                    Sequential [ NewVar(i, trValue); tr body ]
                else
                    Let (i, trValue, tr body)
        | P.LetRec(defs, body) ->
            let mutable env = env
            let ids = defs |> List.map (fun (id, _, _) ->
                let i = namedId (Some env) false id
                env <- env.WithVar(i, id, if isByRef id.FullType then ByRefArg else LocalVar)
                i
            )
            let inline tr x = transformExpression env x
            LetRec (
                Seq.zip ids defs 
                |> Seq.map (fun (i, (_, v, _)) -> i, tr v) |> List.ofSeq, 
                tr body
            )
        | P.CallWithWitnesses(this, meth, typeGenerics, methodGenerics, witnesses, arguments) ->
            let inline tr x = transformExpression env x
            let extensionWitnesses =
                witnesses |> List.choose (fun witness ->
                    let rec readWitness args body =
                        match body with
                        | P.Lambda(arg, body) ->
                            readWitness (sr.ReadType env.TParams arg.FullType :: args) body
                        | P.Call(_, memberValue, _, _, _) when memberValue.IsExtensionMember && not memberValue.IsInstanceMember ->
                            let signature =
                                Method {
                                    MethodName = memberValue.LogicalName
                                    Parameters = List.rev args
                                    ReturnType = sr.ReadType env.TParams body.Type
                                    Generics = 0
                                }
                            Some (signature, tr witness)
                        | _ -> None
                    readWitness [] witness
                )
            let useInlineTypeArgs (ts: list<Type>) =
                match env.InlineTypeArgs with
                | [] ->
                    ts
                | types ->
                    let trTypes = types |> List.map (fun (n, t) -> n, sr.ReadType env.TParams t)
                    ts |> List.map (fun (tp: Type) -> tp.SubstituteLocalGenerics trTypes)
            let td = sr.ReadAndRegisterTypeDefinition env.Compilation (getDeclaringEntity meth)
            if not extensionWitnesses.IsEmpty then
                match sr.ReadMember meth with
                | Member.Method (_, m) ->
                    env.Compilation.AddCallWitnesses(getSourcePos expr, td, m, extensionWitnesses)
                | _ -> ()
            if td.Value.FullName = "Microsoft.FSharp.Core.Operators" && meth.CompiledName = "Reraise" then
                IgnoredStatementExpr (Throw (Var env.Exception.Value))    
            else
                let t = Generic td (typeGenerics |> List.map (sr.ReadType env.TParams) |> useInlineTypeArgs)
                //let this, arguments =
                //    if meth.IsExtensionMember then
                //        match arguments with
                //        | this :: args -> Some this, args
                //        | _ -> failwith "Extension method call expecting at least one argument"
                //    else
                //        this, arguments
                let preserveStringFill (a: FSharpExpr) =
                    match a with
                    | P.Const (:? string, _) when a.Range <> expr.Range && isStringLiteralSource a.Range ->
                        // Keep literal fills distinct from interpolation fragments through inlining.
                        let typ = sr.ReadType env.TParams a.Type
                        Coerce(tr a, typ, typ)
                    | _ -> tr a
                let trArg =
                    if onlyReadsArguments td meth then transformWithoutCopy env
                    elif arrayModules.Contains td.Value.FullName then transformStored env
                    else transformExpression env
                let args = 
                    arguments |> List.map (fun a ->
                        let ta =
                            if td.Value.FullName = "System.String" && meth.CompiledName = "Concat" then
                                match a with
                                | P.NewArray (_, items) -> NewArray (List.map preserveStringFill items)
                                | _ -> preserveStringFill a
                            else trArg a
                        if isByRef a.Type then
                            match IgnoreExprSourcePos ta with
                            | Application(ItemGet (r, Value (String "get"), _), [], _) -> r
                            | _ -> ta
                        else ta |> removeListOfArray a.Type
                    )
                let args, before =
                    match args with
                    | [ a ] when isUnit arguments.[0].Type ->
                        match IgnoreExprSourcePos a with
                        | Undefined | Value Null -> [], None
                        | _ -> [], Some a     
                    | _ -> args, None
                // `string e` and `e.ToString()` on an enum: the member name, "A, B" for [<Flags>] combinations,
                // otherwise the number, as on .NET (the same table as the C# reader's EnumToString)
                let enumToString =
                    let enumOf (t: FSharpType) =
                        let t = if t.IsAbbreviation then t.AbbreviatedType else t
                        if t.HasTypeDefinition && t.TypeDefinition.IsEnum then Some t.TypeDefinition else None
                    let format (ent: FSharpEntity) (e: Expression) =
                        let table =
                            NewArray [
                                for f in ent.FSharpFields do
                                    match f.LiteralValue with
                                    | Some v when f.IsLiteral ->
                                        yield Value (ReadLiteral v)
                                        yield Value (String f.Name)
                                    | _ -> ()
                            ]
                        let isFlags = ent.Attributes |> Seq.exists (fun a -> a.AttributeType.FullName = "System.FlagsAttribute")
                        let formattingTy = TypeDefinition { Assembly = "WebSharper.StdLib"; FullName = "WebSharper.Formatting" }
                        let objT = NonGenericType Definitions.Obj
                        let fm =
                            Method {
                                MethodName = "FormatEnum"
                                Parameters = [ objT; ArrayType(objT, 1); NonGenericType Definitions.Bool ]
                                ReturnType = NonGenericType Definitions.String
                                Generics = 0
                            }
                        Call(None, NonGeneric formattingTy, NonGeneric fm, [ e; table; Value (Bool isFlags) ])
                    if meth.CompiledName <> "ToString" then None
                    elif td.Value.FullName = "Microsoft.FSharp.Core.Operators" then
                        match methodGenerics, args with
                        | [ g ], [ a ] -> enumOf g |> Option.map (fun ent -> format ent a)
                        | _ -> None
                    else
                        match this, arguments with
                        | Some th, [] -> enumOf th.Type |> Option.map (fun ent -> format ent (tr th))
                        | _ -> None
                let call =
                    match enumToString with
                    | Some e -> e
                    | None ->
                    match sr.ReadMember meth with
                    | Member.Method (isInstance, m) -> 
                        /// `arr.Length` for T[]
                        let lengthOfArray =
                            if td = Definitions.Array && m = Definitions.ArrayLength then
                                match this with
                                | Some (P.Coerce (_, arr)) | Some arr ->
                                    // `T array` is an abbreviation
                                    let t = getOrigType arr.Type
                                    if t.HasTypeDefinition && t.TypeDefinition.IsArrayType && t.TypeDefinition.ArrayRank = 1 then
                                        Some arr
                                    else None
                                | _ -> None
                            else None
                        if td = Definitions.IntrinsicFunctions && m = Definitions.CheckThis then
                            env.ThisVar
                        elif Option.isSome lengthOfArray then
                            ItemGet(tr lengthOfArray.Value, Value (String "length"), NoSideEffect)
                        else
                            let mt = Generic m (methodGenerics |> List.map (sr.ReadType env.TParams) |> useInlineTypeArgs)
                            // `super` only has the methods and accessors, the field of a `member val` is on `this`
                            let trTarget e =
                                match e with
                                | P.BaseValue _ when (meth.IsPropertyGetterMethod || meth.IsPropertySetterMethod) && not meth.IsDispatchSlot ->
                                    env.ThisVar
                                | _ -> trTarget e
                            if isInstance then
                                Call (Option.map trTarget this, t, mt, args)
                            else 
                                if meth.IsInstanceMember && not meth.IsExtensionMember then
                                    CallNeedingMoreArgs (None, t, mt, Option.toList (Option.map trTarget this) @ args)
                                else 
                                    Call (None, t, mt, Option.toList (Option.map trTarget this) @ args)
                    | Member.Implementation (i, m) ->
                        let t = Generic i (typeGenerics |> List.map (sr.ReadType env.TParams) |> useInlineTypeArgs)
                        let mt = Generic m (methodGenerics |> List.map (sr.ReadType env.TParams) |> useInlineTypeArgs)
                        Call (Option.map trTarget this, t, mt, args)
                    | Member.Override (_, m) ->
                        let mt = Generic m (methodGenerics |> List.map (sr.ReadType env.TParams) |> useInlineTypeArgs)
                        Call (Option.map trTarget this, t, mt, args)
                    | Member.Constructor c -> Ctor (t, c, args)
                    | Member.StaticConstructor -> parsefailf "Invalid: direct call to static constructor" 
                let call = copyStructItems env td meth arguments expr.Type call
                match before with
                | None -> call
                | Some a -> Sequential [a; call]
        | P.Sequential _ ->
            let rec getSeq acc expr =
                match expr with            
                | P.Sequential (f, s) ->
                    getSeq (f :: acc) s   
                | _ -> expr :: acc
            getSeq [] expr |> List.rev |> List.map tr |> Sequential
        | P.Const (null, t) when isUnit t ->
            // `()` is read as a null constant, but every other unit value
            // (`ignore x`, unit-returning calls) is undefined; keep them equal.
            Undefined
        | P.Const (value, _) ->
            Value(ReadLiteral value)
        | P.IfThenElse (cond, then_, else_) ->
            let trCond = tr cond
            match trCond with
            | IsClientCall b ->
                if b then tr then_ else tr else_
            | _ ->
                Conditional(trCond, tr then_, tr else_)    
        | P.NewObject (ctor, typeGenerics, arguments) -> 
            let td = sr.ReadAndRegisterTypeDefinition env.Compilation (getDeclaringEntity ctor)
            let t = Generic td (typeGenerics |> List.map (sr.ReadType env.TParams))
            let args = List.map tr arguments
            let args, before =
                match args with
                | [ a ] when isUnit arguments.[0].Type ->
                    match IgnoreExprSourcePos a with
                    | Undefined | Value Null -> [], None
                    | _ -> [], Some a     
                | _ -> args, None
            let call =
                match sr.ReadMember ctor with
                | Member.Constructor c -> Ctor (t, c, args)
                | _ -> parsefailf "Expected a constructor call"
            match before with
            | None -> call
            | Some a -> Sequential [a; call]
        | P.TryFinally (body, final, _, _) ->
            let res = newId()
            StatementExpr (TryFinally(VarSetStatement(res, tr body), ExprStatement (tr final)), Some res)
        | P.TryWith (body, var, filter, e, catch, _, _) -> // TODO: var, filter?
            let err = namedId (Some env) false e
            let res = newId()
            StatementExpr (
                TryWith(VarSetStatement(res, tr body), 
                    Some err, 
                    (VarSetStatement(res, transformExpression (env.WithException(err, e)) catch)))
                , Some res)
        | P.NewArray (_, items) ->
            NewArray (items |> List.map trStored)              
        | P.NewTuple (typ, items) ->
            match sr.ReadType env.TParams typ with
            | TupleType (ts, _) ->
                NewTuple ((items |> List.map tr), ts)    
            | _ -> failwith "Expecting a tuple type for NewTuple"
        | P.WhileLoop (cond, body, _) ->
            IgnoredStatementExpr(While(tr cond, Capturing().CaptureValueIfNeeded(tr body)))
        | P.ValueSet (var, value) ->
            if var.IsModuleValueOrMember then
                let td = sr.ReadAndRegisterTypeDefinition env.Compilation (getDeclaringEntity var)
                match sr.ReadMember var with
                | Member.Method (_, m) ->
                    let me = m.Value
                    let setm =
                        NonGeneric <| Method {
                            MethodName = "set_" + me.MethodName   
                            Parameters = [ me.ReturnType ]
                            ReturnType = VoidType
                            Generics = 0
                        }
                    Call (None, NonGeneric td, setm, [trStored value])
                | _ -> parsefailf "Module member is not a method"
            else
                let v, k = env.LookupVar var
                match k with
                | LocalVar -> Void(VarSet(v, trStored value)) 
                | FuncArg -> failwith "function argument cannot be set"
                | ByRefArg -> SetRef (Var v) (trStored value)
                | ThisArg -> failwith "'this' parameter cannot be set"
                | InlineVar _ -> failwith "inline let cannot be set"
        | P.TupleGet (_, i, tuple) ->
            ItemGet(tr tuple, Value (Int i), Pure)   
        | P.FastIntegerForLoop (start, end_, body, up, _, _) ->
            let j = newId()
            let i, trBody =
                match IgnoreExprSourcePos (tr body) with
                | Function ([i], _, _, ExprStatement b) -> i, b
                | _ -> parsefailf "Unexpected form of consumeExpr in FastIntegerForLoop pattern"    
            let i = i.ToMutable()
            For (
                Some (Sequential [NewVar(i, tr start); NewVar (j, tr end_)]), 
                Some (if up then Binary(Var i, BinaryOperator.``<=``, Var j) else Binary(Var i, BinaryOperator.``>=``, Var j)), 
                Some (if up then MutatingUnary(MutatingUnaryOperator.``()++``, Var i)  else MutatingUnary(MutatingUnaryOperator.``()--``, Var i)), 
                Capturing(i).CaptureValueIfNeeded(trBody)
            ) |> IgnoredStatementExpr
        | P.TypeTest (typ, expr) ->
            TypeCheck (tr expr, sr.ReadType env.TParams typ)
        | P.Coerce (typ, expr) ->
            Coerce (tr expr, sr.ReadType env.TParams expr.Type, sr.ReadType env.TParams typ)  
        | P.NewUnionCase (typ, case, exprs) ->
            let t =
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a union type"
            if t.Entity = Definitions.List then
                let rec getItems acc e =
                    match e with 
                    | P.NewUnionCase (_, _, [h; t]) ->
                        getItems (h :: acc) t 
                    | P.NewUnionCase (_, _, []) ->
                        Some (List.rev acc)
                    | _ -> None
                match exprs with
                | [] ->
                    NewUnionCase(t, case.CompiledName, [])
                | [h; r] -> 
                    match getItems [ h ] r with
                    | Some fromArr -> 
                        Call(None, NonGeneric Definitions.ListModule, NonGeneric Definitions.ListOfArray, [ NewArray (fromArr |> List.map tr) ])    
                    | None ->
                        NewUnionCase(t, case.CompiledName, exprs |> List.map tr) 
                | _ -> parsefailf "Invalid number of union fields for FSharpList"
            else
                NewUnionCase(t, case.CompiledName, exprs |> List.map tr)
        | P.UnionCaseGet (expr, typ, case, field) ->
            let t =
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a union type"
            UnionCaseGet(tr expr, t, case.CompiledName, field.Name)
        | P.UnionCaseTest (expr, typ, case) ->
            let t =
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a union type"
            UnionCaseTest(tr expr, t, case.CompiledName)
        | P.UnionCaseTag (expr, typ) ->
            let t =
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a union type"
            UnionCaseTag(tr expr, t)
        | P.NewRecord (typ, items) ->
            let td = typ.TypeDefinition 
            let t =
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a named type"
            if td.IsFSharpRecord || td.IsFSharpExceptionDeclaration then
                NewRecord (t, Seq.map2 (fun x (f: FSharpField) -> if f.IsMutable then trStored x else tr x) items td.FSharpFields |> List.ofSeq)
            else
                // not set here: static fields, fields with the DefaultValue attribute, and `init@`, added for `as this`
                let fields =
                    td.FSharpFields
                    |> Seq.filter (fun f -> not (f.IsStatic || f.IsDefaultValue || f.IsCompilerGenerated)) |> List.ofSeq
                if items.Length <> fields.Length then
                    parsefailf "Number of val fields and explicit constructor arguments do not match"    
                else                            
                    Sequential [
                        for a, f in Seq.zip items fields ->
                            FieldSet(Some env.ThisVar, t, f.Name, if f.IsMutable then trStored a else tr a)
                    ]
        | P.NewAnonRecord (typ, items) ->
            let t =
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a named type"
            NewRecord (t, List.map tr items)
        | P.DecisionTree (matchValue, cases) ->
            let trMatchVal = transformExpression env matchValue
            let simpleMatchCases = System.Collections.Generic.Dictionary()
            let rec isSimpleMatch mv expr =
                match IgnoreExprSourcePos expr with 
                | Conditional(I.Call(None, td, m, [I.Var c; I.Value v]), I.MatchSuccess (succ, []), elseExpr)
                    when td.Entity.Value.FullName = "Microsoft.FSharp.Core.Operators" && m.Entity.Value.MethodName = "op_Equality" ->
                        Dict.addToMulti simpleMatchCases succ (Some v)
                        match mv with
                        | Some mc -> if mc = c then isSimpleMatch mv elseExpr else None
                        | None -> isSimpleMatch (Some c) elseExpr       
                | MatchSuccess(succ, []) ->
                    Dict.addToMulti simpleMatchCases succ None
                    mv
                | _ -> None
            let simpleMatchValue = 
                match trMatchVal with
                | I.Let (mv, mvalue, expr) -> 
                    isSimpleMatch (Some mv) expr |> Option.map (fun _ -> mvalue)
                | _ -> 
                    isSimpleMatch None trMatchVal |> Option.map Var

            let trCases =
                cases |> List.map (fun (ci, e) ->
                    let mutable env = env 
                    let captures =
                        ci |> List.map (fun cv ->
                            let i = namedId (Some env) false cv
                            env <- env.WithVar (i, cv)
                            i
                        )
                    captures,
                    transformExpression env e
                )
            let okToInline = Array.create cases.Length 0  
            trCases |> List.iteri (fun i (_, e) -> if isTrivialValue e then okToInline.[i] <- -1)
            MatchValueVisitor(okToInline).VisitExpression(trMatchVal)

            if okToInline |> Array.forall (fun i -> i <= 1) then
                InlineMatchValueTransformer(trCases).TransformExpression(trMatchVal)    
            else
                let c = newId()
                let mv = MatchValueTransformer(c, trCases.Length = 2).TransformExpression(trMatchVal)
                let cs = 
                    trCases |> List.map (fun (captures, body) ->
                        match captures with
                        | [] -> body
                        | [capt] ->
                            ReplaceId(capt, c).TransformExpression(body)
                        | _ ->
                            body |> List.foldBack (fun (i, id) body -> 
                                Let(id, ItemGet(Var c, Value (Int i), Pure), body)) (List.indexed captures)
                    )
                
                Sequential [
                    NewVar(c, Undefined)
                    (
                        match cs with
                        | [c1] ->
                            Sequential [mv; c1]
                        | [c1; c2] ->
                            Conditional(mv, c1, c2)
                        | _ ->
                            let res = newId()
                            match simpleMatchValue with
                            | None ->
                                let css =
                                    cs |> List.mapi (fun j e ->
                                        Some (Value (Int j)),
                                        Block [
                                            VarSetStatement(res, e) 
                                            Break None 
                                        ]
                                    )
                                StatementExpr(Switch(mv, css), Some res)
                            | Some smv ->
                                let css =
                                    cs |> List.mapi (fun j e ->
                                        simpleMatchCases.[j] |> List.map (Option.map Value),
                                        Block [
                                            VarSetStatement(res, e) 
                                            Break None 
                                        ]
                                    )
                                StatementExpr(CSharpSwitch(smv, css), Some res)    
                    )
                ]

        | P.DecisionTreeSuccess (index, results) ->
            MatchSuccess (index, results |> List.map tr)
        | P.ThisValue (typ) ->
            env.ThisVar
        | P.FSharpFieldGet (thisOpt, typ, field) ->
            let t = 
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a named type in FSharpFieldGet"
            FieldGet(thisOpt |> Option.map trTarget, t, field.Name)
        | P.FSharpFieldSet (thisOpt, typ, field, value) ->
            let t = 
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a named type in FSharpFieldSet"
            FieldSet(thisOpt |> Option.map trTarget, t, field.Name, if field.IsMutable then trStored value else tr value)
        | P.ILFieldGet (thisOpt, typ, field) -> 
            let t = 
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a named type in ILFieldGet"
            FieldGet(thisOpt |> Option.map tr, t, field)
        | P.ILFieldSet (thisOpt, typ, field, value) ->
            let t = 
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a named type in ILFieldSet"
            FieldSet(thisOpt |> Option.map tr, t, field, tr value)
        | P.AnonRecordGet (expr, typ, index) ->
            let t =
                match sr.ReadType env.TParams typ with
                | ConcreteType ct -> ct
                | _ -> parsefailf "Expected a named type"
            FieldGet (Some (tr expr), t, typ.AnonRecordTypeDetails.SortedFieldNames.[index])
        | P.AddressOf expr ->
            let isStructUnionOrTupleGet =
                let t = getOrigType expr.Type
                t.IsStructTupleType 
                || t.IsAnonRecordType
                || (
                    t.HasTypeDefinition && (
                        let td = t.TypeDefinition
                        td.IsFSharpUnion && td.IsValueType
                    )    
                )
            if isStructUnionOrTupleGet then
                tr expr     
            else
            let e = IgnoreExprSourcePos (trObj expr)
            match e with
            | Var v ->
                MakeRef e (fun value -> VarSet(v, value)) v.VarType
            | ItemGet(o, i, p) ->
                let ov = newId()
                let iv = newId()
                Let (ov, o, Let(iv, i, MakeRef (ItemGet(Var ov, Var iv, p)) (fun value -> ItemSet(Var ov, Var iv, value)) None))
            | FieldGet(o, t, f) ->
                match o with
                | Some o ->
                    let ov = newId()
                    Let (ov, o, MakeRef (FieldGet(Some (Var ov), t, f)) (fun value -> FieldSet(Some (Var ov), t, f, value)) None)     
                | _ ->
                    MakeRef e (fun value -> FieldSet(None, t, f, value)) None
            | Application(ItemGet (r, Value (String "get"), _), [], _) ->
                r   
            | Call(None, td, m, []) ->
                let me = m.Entity.Value
                let setm =
                    NonGeneric <| Method {
                        MethodName = "set_" + me.MethodName   
                        Parameters = [ me.ReturnType ]
                        ReturnType = VoidType
                        Generics = 0
                    }
                MakeRef e (fun value -> Call(None, td, setm, [value])) None  
            | _ -> failwithf "AddressOf error, unexpected form: %+A" e 
        | P.AddressSet (addr, value) ->
            match addr with
            | P.Value(var) ->
                let v, _ = env.LookupVar var
                SetRef (Var v) (trStored value)
            | _ -> failwith "AddressSet not on a Value"
        | P.ObjectExpr (typ, expr, overrides, interfaces) ->
            let typ' = sr.ReadType env.TParams typ
            let ctor =
                match tr expr with
                | Undefined -> None
                | e -> Some e
            let overrides =
                [
                    for ovr in Seq.append overrides (interfaces |> Seq.collect snd) do
                        let i = sr.ReadAndRegisterTypeDefinition env.Compilation ovr.Signature.DeclaringType.TypeDefinition
                        let s = sr.ReadAbstractSlot env.TParams ovr.Signature
                        let mutable env = env
                        let thisVar, vars =
                            match ovr.CurriedParameterGroups with
                            | [t] :: args ->
                                let thisVar = namedId (Some env) false t
                                env <- env.WithVar(thisVar, t).WithThis(thisVar)
                                let args = 
                                    match args with
                                    | [[ a ]] when isUnit a.FullType -> [[]]
                                    | _ -> args
                                thisVar,
                                args |> Seq.concat |> Seq.map (fun v ->
                                    let vv = namedId (Some env) false v
                                    env <- env.WithVar(vv, v)
                                    vv
                                ) |> List.ofSeq 
                            | _ ->
                                failwith "Wrong `this` argument in object expression override"
                        let b = Function (vars, Some thisVar, Some typ', Return (transformExpression env ovr.Body)) 
                        yield i, s, b
                ]
            ObjectExpr(typ', ctor, overrides)
        | P.DefaultValue typ ->
            if typ.IsGenericParameter && typ.GenericParameter.Constraints |> Seq.exists (fun c -> c.IsReferenceTypeConstraint || c.IsSupportsNullConstraint) then
                Value Null
            else
                DefaultValueOf (sr.ReadType env.TParams typ)
        | P.NewDelegate (typ, arg) ->
            // TODO : loop for exact length of delegate type
            let rec loop acc = function
                | P.Lambda (var, body) -> loop (var :: acc) body
                | body -> (List.rev acc, body)

            match loop [] arg with
            | ([], P.Application (f, _, [P.Const (null, _)])) ->
                tr f
            | [ v ], body when isUnit v.FullType  ->
                Lambda ([], None, transformExpression env body)
            | vars, body ->
                let mutable env = env
                let args = 
                    vars |> List.map (fun v -> 
                        let vv = namedId (Some env) false v
                        env <- env.WithVar(vv, v)
                        vv
                    )
                Lambda (args, Some (sr.ReadType env.TParams body.Type), transformExpression env body)
            | _ -> failwith "Failed to translate delegate creation"
        | P.TypeLambda (gen, expr) ->
            tr expr
        | P.Quote expr -> tr expr
        | P.BaseValue _ -> Base
        | P.ILAsm
            (
                ("[I_ldelema (NormalAddress,false,ILArrayShape [(Some 0, None)],TypeVar 0us)]" 
                    | "[I_ldelema (NormalAddress,false,ILArrayShape [(Some 0, None)],!0)]"
                    | "[I_ldelema (NormalAddress, false, ILArrayShape [(Some 0, None)], !0)]"), _, [ arr; i ]
            ) ->
            let arrId = newId()
            let iId = newId()
            Let (arrId, tr arr, Let(iId, tr i, MakeRef (ItemGet(Var arrId, Var iId, NoSideEffect)) (fun value -> ItemSet(Var arrId, Var iId, value)) None))
        | P.ILAsm ("[I_ldarg 0us]", [], []) ->
            env.ThisVar
        | P.ILAsm ("[AI_ldnull; AI_cgt_un]", [], [ arr ]) ->
            tr arr  
        | P.ILAsm ("[I_ldlen; AI_conv DT_I4]", [], [ arr ]) ->
            ItemGet(tr arr, Value (String "length"), NoSideEffect)
        | P.ILAsm (s, _, _) ->
            parsefailf "Unrecognized ILAsm: %s" s
        | P.TraitCall(sourceTypes, traitName, memberFlags, typeArgs, typeInstantiation, argExprs) ->
            let isInstance = memberFlags.IsInstance
            let witnessOpt =
                env.Witnesses
                |> List.tryFind (fun (n, i, t, _) ->
                    n = traitName
                    && i = isInstance
                    && t = typeArgs
                )
            match witnessOpt with
            | Some (_, _, _, witnessLambda) ->
                let trArgs = argExprs |> List.map (fun a -> isUnit a.Type, tr a)
                curriedApplication witnessLambda trArgs
            | _ ->
                let inlinedRes =
                    match env.InlineTypeArgs with  
                    | [] ->
                        None
                    | types ->
                        let inlTypeArgs =
                            types |> List.map (fun (n, t) -> n, sr.ReadType env.TParams t)
                        let tparams = 
                            inlTypeArgs |> List.map (fun (n, t) -> t)
                        let sourceTypeNames = sourceTypes |> List.map (fun t -> t.GenericParameter.Name)
                        let pars = argExprs |> List.skip (if isInstance then 1 else 0) |> List.map (fun e -> e.Type |> sr.ReadTypeSt true env.TParams)
                        let ret = sr.ReadTypeSt true env.TParams expr.Type
                        let tcSig = FSharpFuncType (TupleType (pars, false), ret)
                        let targetTypeAndMethod =
                            types
                            |> List.choose (fun (n, t) -> 
                                if sourceTypeNames |> List.contains n then
                                    Some t
                                else 
                                    None
                            )
                            |> List.tryPick (fun t -> 
                                if t.HasTypeDefinition then
                                    let rec getAllMembers (t: FSharpEntity) =
                                        match t.BaseType with
                                        | None -> t.TryGetMembersFunctionsAndValues() :> _ seq
                                        | Some bt -> Seq.append (t.TryGetMembersFunctionsAndValues()) (getAllMembers bt.TypeDefinition)
                                    getAllMembers t.TypeDefinition
                                    |> Seq.tryPick (fun mem ->
                                        match sr.ReadMember mem with
                                        | Member.Method(inst, m) when inst = isInstance && m.Value.MethodName = traitName -> 
                                            let mSig = FSharpFuncType (TupleType (m.Value.Parameters, false), m.Value.ReturnType)
                                            if Type.IsGenericCompatible(mSig, tcSig) then
                                                Some (t, m) 
                                            else
                                                None
                                        | _ -> None
                                    )
                                else
                                    None
                            ) 
                        match targetTypeAndMethod with
                        | Some (targetType, targetMethod) -> 
                            match sr.ReadType env.TParams targetType with
                            | ConcreteType td ->
                                let m = Generic targetMethod tparams
                                if isInstance then 
                                    match argExprs |> List.map tr with
                                    | t :: a ->
                                        Call(Some t, td, m, a)
                                    | _ ->
                                        failwith "No `this` value found for instance trait call"
                                else
                                    Call(None, td, m, argExprs |> List.map tr) 
                                |> Some 
                            | _ ->
                                None    
                        | _ ->
                            None
                match inlinedRes with  
                | Some res -> res
                | _ ->
                    let s = sourceTypes |> Seq.map (sr.ReadType env.TParams) |> List.ofSeq
                    let meth =
                        Method {
                            MethodName = traitName
                            Parameters = argExprs |> List.skip (if isInstance then 1 else 0) |> List.map (fun e -> e.Type |> sr.ReadTypeSt true env.TParams)
                            ReturnType = sr.ReadTypeSt true env.TParams expr.Type
                            Generics   = 0
                        } 
                    let m = Generic meth (typeInstantiation @ typeArgs |> List.map (sr.ReadType env.TParams))
                    if isInstance then 
                        match argExprs |> List.map tr with
                        | t :: a ->
                            TraitCall(Some t, s, m, a)
                        | _ ->
                            failwith "No this value found for instance trait call"
                    else
                        TraitCall(None, s, m, argExprs |> List.map tr)  
        | P.UnionCaseSet _ ->
            parsefailf "UnionCaseSet pattern is only allowed in FSharp.Core"
        | _ -> parsefailf "F# expression not recognized"
    with e ->
        let msg =
            match e with
            | ParseError m -> m
            | _ -> "Error while reading F# code: " + e.Message + " " + e.StackTrace
        env.Compilation.AddError(Some (getSourcePos expr), WebSharper.Compiler.SourceError msg)
        errorPlaceholderWith msg        
    |> withSourcePos expr

type FSharp.Compiler.Text.Range with
    member this.AsSourcePos =
        {
            FileName = System.IO.Path.GetFileName(this.FileName)
            Start = this.StartLine, this.StartColumn
            End = this.EndLine, this.EndColumn
        }

let contentModule =
    TypeDefinition {
        Assembly = "WebSharper.Sitelets"
        FullName = "WebSharper.Sitelets.ContentModule"
    }

let uiContentType =
    TypeDefinition {
        Assembly = "WebSharper.UI"
        FullName = "WebSharper.UI.Server.Content"
    }

let contentType =
    TypeDefinition {
        Assembly = "WebSharper.Sitelets"
        FullName = "WebSharper.Sitelets.FSharpContent"
    }

let rec (|ConstList|_|) l =
    match l with
    | P.Const (value, _) :: ConstList rest -> Some (value :: rest)
    | [] -> Some []
    | _ -> None

let getBundleMethod (typ: TypeDefinition, m: Method, arguments: FSharpExpr list) =
    if typ = contentModule && (m.Value.MethodName = "Bundle" || m.Value.MethodName = "BundleScope") then
        match arguments[0] with
        | P.Const (value, _) ->
            Ok [ string value ]
        | a ->
            Error $"Content.{m.Value.MethodName} Bundle argument must be constant string"   
    elif typ = contentModule && m.Value.MethodName = "BundleScopes" then
        match arguments[0] with
        | P.NewArray (_, ConstList values) ->
            Ok (values |> List.map string)
        | a ->
            Error "Content.BundleScopes Bundles argument must be constant array of strings"   
    elif typ = contentType && m.Value.MethodName.StartsWith "PageFromFile" then
        match arguments[0] with
        | P.Const (path, _) ->
            Ok [ System.IO.Path.GetFileNameWithoutExtension (string path) ]
        | a ->
            Error "Content.PageFromFile path argument must be constant string"   
    elif (typ = contentType || typ = uiContentType) && m.Value.MethodName.StartsWith "Page" && arguments.Length > 1 then
        match arguments |> List.last with
        | P.NewUnionCase (_, c, [ P.Const (value, _) ]) when c.Name = "Some" ->
            Ok [ string value ]
        | P.NewUnionCase (_, c, _) when c.Name = "None" ->
            Ok []
        | _ ->
            Error "Content.Page Bundle argument must be constant string" 
    else
        Ok []

let rec isWebControlType (cls: FSharpEntity) =
    match cls.TryFullName with
    | Some "WebSharper.Web.FSharpInlineControl"
    | Some "WebSharper.Web.InlineControl" ->
        false
    | _ ->
        match cls.BaseType with
        | Some bCls ->
            match bCls.TypeDefinition.TryFullName with
            | Some "WebSharper.Web.Control" -> 
                true
            | _ -> 
                isWebControlType bCls.TypeDefinition
        | _ -> false

// Searches for calls within server-side code to method with JavaScript-enabled parameters.
// These quotations or auto-quoted expressions passed are then translated by WebSharper.
let scanExpression (env: Environment) (containingMethodName: string) (expr: FSharpExpr) =
    let vars = Dictionary<FSharpMemberOrFunctionOrValue, FSharpExpr>()
    let quotations = ResizeArray()
    let rec scan bundleScope (expr: FSharpExpr) =
        let default'() =
            List.iter (scan bundleScope) expr.ImmediateSubExpressions
        try
            let storeExprTranslation bundleScope (mem: FSharpMemberOrFunctionOrValue) (indexes: int[]) (arguments: FSharpExpr list) =
                let pars = mem.CurriedParameterGroups |> Seq.concat |> Array.ofSeq
                indexes |> Array.iter (fun i ->
                    let arg = arguments[i]
                    let e, withValue =
                        match arg with
                        | P.Quote e -> Some e, false
                        | P.Call(None, wv, _, _, [_; P.Quote e]) 
                            when wv.FullName = "Microsoft.FSharp.Quotations.WithValue" -> Some e, true
                        | P.Value v ->
                            match vars.TryGetValue v with
                            | true, e -> Some e, false
                            | false, _ -> None, false
                        | _ -> None, false
                    let expectWithValue =
                        pars[i].Attributes |> Seq.exists (fun a -> 
                            a.AttributeType.FullName = "Microsoft.FSharp.Core.ReflectedDefinitionAttribute"
                            && a.ConstructorArguments |> Seq.exists (fun (_, v) -> v = true)
                        )
                    match e with
                    | Some e ->
                        let pos = e.Range.AsSourcePos
                        if expectWithValue && not withValue then
                            env.Compilation.AddWarning(Some pos, SourceWarning "Auto-quoted argument expected to have access to server-side value. Use `( )` instead of `<@ @>`.")   
                        let trE = transformExpression env e
                        let argTypes = [ for (v, _, _) in env.FreeVars -> env.SymbolReader.ReadType Map.empty v.FullType ]
                        let needsDeserialization (t: Type) =
                            if t.CanHaveDeserializer then
                                env.Compilation.AddTypeNeedingDeserialization(t, pos, bundleScope)
                        List.iter needsDeserialization argTypes
                        // captured values are passed from the server as JSON, which can't contain functions (#1208)
                        for (v, _, _) in env.FreeVars do
                            let t = getOrigType v.FullType
                            if t.IsFunctionType || (t.HasTypeDefinition && t.TypeDefinition.IsDelegate) then
                                let msg =
                                    sprintf "Client-side code uses '%s', a function defined in server-side code, which cannot be passed to the client. Define it inside the client-side code, or as a top-level function with the JavaScript attribute." v.DisplayName
                                env.Compilation.AddError(Some pos, SourceError msg)
                        let retTy = env.SymbolReader.ReadType Map.empty e.Type
                        let qm =
                            Method {
                                Generics = 0
                                MethodName = sprintf "%s$%i$%i" containingMethodName (fst pos.Start) (snd pos.Start)
                                Parameters = argTypes
                                ReturnType = retTy
                            }
                        let argNames = [ for (v, _, _) in env.FreeVars -> v.LogicalName ]
                        let f = Lambda([ for (_, id, _) in env.FreeVars -> id ], None, trE)
                        // emptying FreeVars so that env can be reused for reading multiple quotation arguments
                        env.FreeVars.Clear()
                        // if the quotation is a single static call, the runtime fallback will be able to 
                        // handle it without introducing a pre-compiled function for it
                        let isTrivial =
                            match trE with 
                            | I.Call(None, _, _, args) ->
                                args |> List.forall (function I.Var _ | I.Value _ -> true | _ -> false)
                            | _ -> false
                        if not isTrivial then
                            quotations.Add(pos, qm, argNames, f, bundleScope) 
                        else
                            match trE with 
                            | I.Call(None, td, m, _) ->
                                env.Compilation.AddQuotedMethod(td.Entity, m.Entity, bundleScope)
                                // the runtime calls the method, passing the items of a ParamArray argument separately
                                match e with
                                | P.Call(_, meth, _, _, _) ->
                                    match meth.CurriedParameterGroups |> Seq.concat |> Seq.tryLast with
                                    | Some p when p.IsParamArrayArg ->
                                        match env.SymbolReader.ReadType Map.empty p.Type with
                                        | ArrayType (t, 1) -> needsDeserialization t
                                        | _ -> ()
                                    | _ -> ()
                                | _ -> ()
                            | _ -> ()
                    | None -> scan bundleScope arg
                )
            
            match expr with
            | P.Let ((id, (P.Quote value), _), body) ->
                // I'd rather pass around a Map than do this dictionary mutation,
                // but the type FSharpMemberOrFunctionOrValue isn't comparable :(
                vars.[id] <- value
                scan bundleScope body
                vars.Remove(id) |> ignore
            | P.Call(this, meth, typeGenerics, methodGenerics, arguments) ->
                let typ = env.SymbolReader.ReadTypeDefinition(getDeclaringEntity meth)
                match env.SymbolReader.ReadMember(meth) with
                | Member.Method(_, m) ->
                    // the feature objects are created by the compilation, again when a recorded read is replayed
                    let requiredFeatures =
                        meth.Attributes
                        |> Seq.choose (fun a ->
                            if a.AttributeType.FullName = "WebSharper.RequireFeatureAttribute" then
                                let args = env.SymbolReader.AttributeReader.GetCtorArgs a
                                let typeArg = env.SymbolReader.AttributeReader.GetTypeDef args[0]
                                let param =
                                    args
                                    |> Array.tryItem 1
                                    |> Option.map (fun a ->
                                        match a with
                                        | :? FSharpType as t ->
                                            Choice1Of2 (env.SymbolReader.ReadType Map.empty t)
                                        | _ -> Choice2Of2 a
                                    )
                                let create () =
                                    let paramArg =
                                        param |> Option.map (function
                                            | Choice1Of2 t -> Reflection.LoadType t |> box
                                            | Choice2Of2 a -> a
                                        )
                                    try
                                        let loadedType = WebSharper.Core.AST.Reflection.LoadTypeDefinition typeArg
                                        System.Activator.CreateInstance(loadedType), paramArg
                                    with _ ->
                                        failwithf "Could not create instance of required feature type %s" typeArg.Value.FullName
                                Some create
                            else
                                None
                        )
                    for create in requiredFeatures do
                        env.Compilation.AddRequiredFeature(Some (typ, m), create, bundleScope)
                    let newBundleScope = 
                        match getBundleMethod (typ, m, arguments) with
                        | Ok scope -> scope
                        | Error err ->
                            if env.Compilation.AssemblyName <> "WebSharper.UI" then // allow Content.Page redirect in WS.UI
                                let pos = expr.Range.AsSourcePos
                                env.Compilation.AddError(Some pos, SourceError err)    
                            []
                    let bundleScope = newBundleScope @ bundleScope
                    match env.Compilation.TryLookupQuotedArgMethod(typ, m) with
                    | Some indexes ->
                        Option.iter (scan bundleScope) this
                        arguments |> List.iteri (fun i a -> 
                            if indexes |> Array.contains i |> not then
                                scan bundleScope a
                        )
                        storeExprTranslation bundleScope meth indexes arguments
                    | _ -> 
                        List.iter (scan bundleScope) expr.ImmediateSubExpressions
                | _ -> default'()
            | P.NewObject(ctor, typeList, arguments) ->
                let e = getDeclaringEntity ctor
                let typ = env.SymbolReader.ReadTypeDefinition(e)
                match env.SymbolReader.ReadMember(ctor) with
                | Member.Constructor(con) ->
                    match env.Compilation.TryLookupQuotedConstArgMethod(typ, con) with
                    | Some indexes ->
                        arguments |> List.iteri (fun i a -> 
                            if indexes |> Array.contains i |> not then
                                scan bundleScope a
                        )
                        storeExprTranslation bundleScope ctor indexes arguments
                    | _ -> 
                        if isWebControlType e then
                            let typArgs = typeList |> List.map (env.SymbolReader.ReadType env.TParams)
                            let pos = expr.Range.AsSourcePos
                            env.Compilation.AddWebControl(GenericType typ typArgs, pos, bundleScope)
                            default'()    
                        else
                            default'()
                | _ -> default'()
            | _ -> default'()
        with 
        | e when e.Message.Contains "IL call" -> 
            // some TP-s can create code that FCS fails to expose, ignore that
            // see https://github.com/dotnet-websharper/core/issues/904
            ()
    scan [] expr
    quotations :> _ seq
