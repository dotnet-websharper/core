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

module internal WebSharper.Compiler.CSharp.CodeReader

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.CSharp.Syntax      
open Microsoft.CodeAnalysis.Operations

open WebSharper.Core
open WebSharper.Core.AST
open WebSharper.Compiler.CompilationHelpers
open WebSharper.Compiler.Breaker

module A = WebSharper.Compiler.AttributeReader
            
open WebSharper.Compiler.CSharp.RoslynHelpers

open System.Collections.Generic

type CSharpParameter =
    {
        ParameterId : Id
        Symbol : IParameterSymbol
        DefaultValue : option<Expression>
        Type : Type
        RefOrOut : bool
    }

    static member New name =    
        {
            ParameterId = Id.New()
            Symbol = null
            DefaultValue = None
            Type = NonGenericType Definitions.Obj
            RefOrOut = false
        }

    static member New (name, typ) =    
        {
            ParameterId = Id.New(name)
            Symbol = null
            DefaultValue = None
            Type = typ
            RefOrOut = false
        }

module Seq =
    open System.Linq

    let inline equals (s1: _ seq) (s2: _ seq) = s1.SequenceEqual(s2)

type CSharpMethod =
    {
        IsStatic : bool
        Parameters : list<CSharpParameter>
        This : option<Id>
        Body : Statement
        IsAsync : bool
        ReturnType : Type
    }  

type CSharpConstructorInitializer =
    | ThisInitializer of Constructor * list<Expression> * (Expression -> Expression)
    | BaseInitializer of Concrete<TypeDefinition> * Constructor * list<Expression> * (Expression -> Expression)

type CSharpConstructor =
    {
        Parameters : list<CSharpParameter>
        Body : Statement
        Initializer : option<CSharpConstructorInitializer>
    }

type CSharpSwitchLabel =
    | DefaultLabel 
    | ConstantLabel of Expression
    | PatternLabel of (Id -> Expression)

type CSharpRecordDataMember =
    | CSharpRecordProperty of IPropertySymbol * Method
    | CSharpRecordField of IFieldSymbol * Type 

type CSharpRecord =
    {
        PositionalFields : list<CSharpParameter * Method>
        OtherFields : list<CSharpRecordDataMember>
        BaseCall : Concrete<TypeDefinition> * Constructor * list<Expression> * (Expression -> Expression)
    }

type RemoveBreaksTransformer() =
    inherit StatementTransformer()

    override this.TransformStatement s =
        match s with
        | Break None -> Empty
        | For _
        | ForIn _
        | While _
        | DoWhile _
        | Switch _ ->
            s
        | _ -> base.TransformStatement s

let removeBreaksTr = RemoveBreaksTransformer()

let textSpans =
    System.Runtime.CompilerServices.ConditionalWeakTable()

let mutable saveTextSpans = false

let getSourcePosOfSpan (ts: Text.TextSpan) (span: FileLinePositionSpan) =
    let res =
        {   
            FileName = span.Path
            Start = 
                let pos = span.StartLinePosition
                pos.Line + 1, pos.Character + 1
            End = 
                let pos = span.EndLinePosition
                pos.Line + 1, pos.Character + 1
        }
    if saveTextSpans then textSpans.Add(res, ref ts)
    res

let getSourcePos (x: CSharpSyntaxNode) =
    let ts = x.Span
    getSourcePosOfSpan ts (x.SyntaxTree.GetLineSpan ts)

let getSourcePosOfSyntaxReference (x: SyntaxReference) =
    let ts = x.Span
    getSourcePosOfSpan ts (x.SyntaxTree.GetLineSpan ts)

let withExprSourcePos (x: CSharpSyntaxNode) expr =
    ExprSourcePos (getSourcePos x, IgnoreExprSourcePos expr)

let withStatementSourcePos (x: CSharpSyntaxNode) statement =
    StatementSourcePos (getSourcePos x, IgnoreStatementSourcePos statement)

exception TransformError of obj * message: string with
    override this.Message = this.message    

let inline err node message = raise (TransformError (node, message)) 
let inline errf node x = Printf.kprintf (err node) x

let inline TODO x = 
    let xn = x.GetType().Name
    failwithf "Syntax currently not supported for client side: %s" (xn.[.. xn.Length - 5])  

let inline NotSupported x = 
    failwithf "Syntax not supported for client side: %s" x

module M = Metadata

let rec getTypedConstantValue (c: TypedConstant) =
    match c.Kind with
    | TypedConstantKind.Array ->
        c.Values |> Seq.map getTypedConstantValue |> Array.ofSeq |> box
    | _ -> c.Value 

/// Signature of an anonymous delegate type, with the default values of the parameters
let anonymousDelegateFormat =
    SymbolDisplayFormat(
        typeQualificationStyle = SymbolDisplayTypeQualificationStyle.NameAndContainingTypesAndNamespaces,
        genericsOptions = SymbolDisplayGenericsOptions.IncludeTypeParameters,
        memberOptions = (SymbolDisplayMemberOptions.IncludeParameters ||| SymbolDisplayMemberOptions.IncludeType ||| SymbolDisplayMemberOptions.IncludeRef),
        parameterOptions = (SymbolDisplayParameterOptions.IncludeType ||| SymbolDisplayParameterOptions.IncludeName ||| SymbolDisplayParameterOptions.IncludeDefaultValue ||| SymbolDisplayParameterOptions.IncludeParamsRefOut),
        miscellaneousOptions = SymbolDisplayMiscellaneousOptions.UseSpecialTypes
    )

let numericTypes =
    HashSet [
        "System.Byte" 
        "System.SByte"
        "System.Int16"
        "System.Int32"
        "System.UInt16" 
        "System.UInt32" 
        "System.Single" 
        "System.Double" 
    ]

/// C# integer arithmetic is unchecked by default: an overflowing result wraps around to the type's size
/// (int.MaxValue + 1 == int.MinValue). JavaScript numbers don't, so results are cut to the type here.
/// The cutting is shared with the F# operators (WebSharper.Core.Macros.wrapIntegral).
let wrapIntegral (t: ITypeSymbol) (e: Expression) =
    if isNull t then e else
    let name =
        match t.SpecialType with
        | SpecialType.System_Int32 -> "System.Int32"
        | SpecialType.System_UInt32 -> "System.UInt32"
        | SpecialType.System_Int16 -> "System.Int16"
        | SpecialType.System_UInt16 -> "System.UInt16"
        | SpecialType.System_SByte -> "System.SByte"
        | SpecialType.System_Byte -> "System.Byte"
        | SpecialType.System_Int64 -> "System.Int64"
        | SpecialType.System_UInt64 -> "System.UInt64"
        | _ -> ""
    WebSharper.Core.Macros.wrapIntegral name e

/// Whether `x++`/`x--` on the type needs the wrapping above: int and long keep JavaScript's ++/--,
/// overflowing them by one step is not practical
let incrNeedsWrap (t: ITypeSymbol) =
    not (isNull t) &&
    match t.SpecialType with
    | SpecialType.System_UInt32 | SpecialType.System_Int16 | SpecialType.System_UInt16
    | SpecialType.System_SByte | SpecialType.System_Byte | SpecialType.System_UInt64 -> true
    | _ -> false

/// The underlying type of a Nullable and true, or the type itself and false
let (|NullableOrNot|) typ =
    match typ with
    | ConcreteType { Entity = td; Generics = [ t ] } when td.Value.FullName = "System.Nullable`1" -> t, true
    | t -> t, false

let incrOrDecrAutoConvertTypes =
    [|
        SpecialType.System_Byte
        SpecialType.System_SByte
        SpecialType.System_Int16
        SpecialType.System_Int32
        SpecialType.System_UInt16
        SpecialType.System_UInt32
        SpecialType.System_Single
        SpecialType.System_Double
        SpecialType.System_Decimal
    |]

let setterOf (getter : Concrete<Method>) =
    let m = getter.Entity.Value
    if not (m.MethodName.StartsWith "get_") then
        failwithf "Invalid getter method: %s" m.MethodName
    { getter with
        Entity = 
            Method {
                MethodName = "set" + m.MethodName.[3 ..]
                ReturnType = VoidType
                Parameters = m.Parameters @ [ m.ReturnType ]
                Generics = m.Generics
            }
    }        

let dynTyp = ConcreteType (NonGeneric Definitions.Dynamic)     

let tryGetUnionValueProperty (typ: ITypeSymbol) =
    let typ, nullable =
        match typ with
        | :? INamedTypeSymbol as nt when nt.OriginalDefinition.SpecialType = SpecialType.System_Nullable_T ->
            nt.TypeArguments[0], true
        | _ -> typ, not (isNull typ) && typ.IsReferenceType
    match typ with
    | :? INamedTypeSymbol as nt when
        nt.DeclaringSyntaxReferences |> Seq.exists (fun r -> r.GetSyntax() :? UnionDeclarationSyntax)
        || nt.GetAttributes() |> Seq.exists (fun a -> a.AttributeClass.ToDisplayString() = "System.Runtime.CompilerServices.UnionAttribute") ->
        nt.GetMembers("Value").OfType<IPropertySymbol>() |> Seq.tryHead |> Option.map (fun p -> p, nullable)
    | _ -> None

/// Type parameters in .NET order: a type nested in a generic type also has those of the types containing it
let rec allTypeParameters (x: INamedTypeSymbol) : seq<ITypeParameterSymbol> =
    if isNull x then Seq.empty else
    Seq.append (allTypeParameters x.ContainingType) x.TypeParameters

/// The number of type parameters in scope outside the ones of a method: those of the containing types,
/// and for a local function or lambda, those of the methods and local functions containing it
let rec outerTypeParameterCount (m: IMethodSymbol) =
    match m.ContainingSymbol with
    | :? IMethodSymbol as c when m.MethodKind = MethodKind.LocalFunction || m.MethodKind = MethodKind.AnonymousFunction ->
        outerTypeParameterCount c + c.TypeParameters.Length
    | _ -> Seq.length (allTypeParameters m.ContainingType)

/// The getter of a property, inherited if the property is an override of only the setter
let rec getMethodOf (p: IPropertySymbol) =
    if isNull p.GetMethod && not (isNull p.OverriddenProperty) then getMethodOf p.OverriddenProperty else p.GetMethod

/// The setter of a property, inherited if the property is an override of only the getter
let rec setMethodOf (p: IPropertySymbol) =
    if isNull p.SetMethod && not (isNull p.OverriddenProperty) then setMethodOf p.OverriddenProperty else p.SetMethod

type SymbolReader(comp : WebSharper.Compiler.Compilation) as self =
    let mutable isFieldProperty = fun (_: IPropertySymbol) -> false
    let getTypeFullName (t: ITypeSymbol) =
        let rec getNamespaceOrTypeAddress acc (symbol: INamespaceOrTypeSymbol) =
            match symbol.ContainingNamespace with
            | null -> acc |> String.concat "."
            | ns -> getNamespaceOrTypeAddress (symbol.MetadataName :: acc) ns   

        let rec getTypeAddress acc (symbol: ITypeSymbol) =
            match symbol.ContainingType with
            | null -> 
                let ns = getNamespaceOrTypeAddress [] symbol
                if List.isEmpty acc then ns else
                    ns :: acc |> String.concat "+" 
            | t -> getTypeAddress (symbol.MetadataName :: acc) t
        getTypeAddress [] t

    let getContainingAssemblyName (t: ITypeSymbol) =
        match t.ContainingAssembly with
        | null -> comp.AssemblyName
        | a ->
            match getTypeFullName t with
            | "" -> a.Name
            | t ->
                match AssemblyConventions.StandardAssemblyNameForTypeNamed t with
                | Some n -> n
                | None -> a.Name

    let getMeth (x: IMethodSymbol) =
        Hashed {
            MethodName = x.Name
            Parameters = self.ReadParameterTypes x
            ReturnType = x.ReturnType |> self.ReadType
            Generics = x.Arity
        }

    let attrReader =
        { new A.AttributeReader<Microsoft.CodeAnalysis.AttributeData>() with
            override this.GetAssemblyName attr = attr.AttributeClass |> getContainingAssemblyName
            override this.GetName attr = attr.AttributeClass.Name
            override this.GetCtorArgs attr = attr.ConstructorArguments |> Seq.map getTypedConstantValue |> Array.ofSeq          
            override this.GetNamedArgs attr = attr.NamedArguments |> Seq.map (fun (KeyValue(n, v)) -> n, getTypedConstantValue v) |> Array.ofSeq
            override this.GetTypeDef o = self.ReadNamedTypeDefinition (o :?> INamedTypeSymbol)
            override this.GetAttributeRedirections attr = attr.AttributeClass.GetAttributes() |> Array.ofSeq
        }

    member this.RegisterCustomType def (td: INamedTypeSymbol) =
        if not (comp.HasCustomTypeInfo def) then
            // the types of the definition, not of its first use: `T` of `EventHandler<T>` instead of a type argument
            let inv = td.OriginalDefinition.DelegateInvokeMethod
            if not (isNull inv) then
                let info =
                    M.DelegateInfo {
                        DelegateArgs =                                
                            inv.Parameters |> Seq.map (fun p -> 
                                this.ReadParameterType p, 
                                if p.IsOptional then Some (ReadLiteral p.ExplicitDefaultValue) else None
                            ) |> List.ofSeq
                        ReturnType = this.ReadType inv.ReturnType
                    }
                comp.AddCustomType(def, info)
            elif td.MetadataName.StartsWith("<>f__AnonymousType") then
                let fields =
                    td.GetMembers()
                    |> Seq.choose (function
                        | :? IPropertySymbol as p when not p.IsStatic && p.Parameters.Length = 0 ->
                            Some p.Name
                        | _ -> None
                    )
                    |> Seq.sort
                    |> List.ofSeq
                match fields with
                | [] -> ()
                | _ -> comp.AddCustomType(def, M.FSharpAnonRecordInfo fields)

    member this.ReadNamedTypeDefinition (x: INamedTypeSymbol) =
        let rec getNamespaceOrTypeAddress acc (symbol: INamespaceOrTypeSymbol) =
            match symbol.ContainingNamespace with
            | null -> acc |> String.concat "."
            | ns -> getNamespaceOrTypeAddress (symbol.MetadataName :: acc) ns   

        let rec getTypeAddress acc (symbol: INamedTypeSymbol) =
            match symbol.ContainingType with
            | null -> 
                let ns = getNamespaceOrTypeAddress [] symbol
                if List.isEmpty acc then ns else
                    ns :: acc |> String.concat "+" 
            | t -> getTypeAddress (symbol.MetadataName :: acc) t           

        let res =
            Hashed {
                Assembly = comp.FindProxiedAssembly(getContainingAssemblyName x)
                FullName =
                    if x.IsAnonymousType && x.TypeKind = TypeKind.Delegate then
                        // anonymous delegates (lambdas with default values or params) all have an empty name,
                        // their signature tells them apart
                        "<>f__AnonymousDelegate" + x.DelegateInvokeMethod.ToDisplayString(anonymousDelegateFormat)
                    else getTypeFullName x
            }

        this.RegisterCustomType res x

        res

    member this.ReadNamedType (x: INamedTypeSymbol) = 
        if isNull x then
            // TODO: handle dynamic by cheking symbol.ContainingSymbol before calling sr.ReadNamedType
            NonGeneric Definitions.Dynamic     
        else          
            //let x = if x.IsTupleType then x.TupleUnderlyingType else x
            let ta = this.GetTypeArguments x
            let td = this.ReadNamedTypeDefinition x
            Generic td ta
    
    member this.GetTypeArguments (x: INamedTypeSymbol) =
        let rec get (x: INamedTypeSymbol) =
            match x.ContainingType with
            | null -> x.TypeArguments |> Seq.map this.ReadType
            | ct -> Seq.append (get ct) (x.TypeArguments |> Seq.map this.ReadType)
        get x |> List.ofSeq

    member this.RecognizeNamedType (x: INamedTypeSymbol) =
        if x.IsTupleType then
            TupleType (x.TupleElements |> Seq.map (fun f -> this.ReadType f.Type) |> List.ofSeq, true)  
        else
        let ta = this.GetTypeArguments x
        let td = this.ReadNamedTypeDefinition x
        let tName = td.Value.FullName
        if tName.StartsWith "System.Tuple" then
            if tName.EndsWith "8" then
                match ta.[7] with
                | TupleType (rest, _) -> TupleType (ta.[.. 6] @ rest, false)
                | _ -> failwith "invalid big tuple type" 
            else TupleType (ta, false)
        elif tName.StartsWith "System.ValueTuple" then
            let te = x.TupleElements |> Seq.map (fun f -> this.ReadType f.Type) |> List.ofSeq
            if tName.EndsWith "8" then
                match te.[7] with
                | TupleType (rest, _) -> TupleType (te.[.. 6] @ rest, true)
                | _ -> failwith "invalid big tuple type" 
            else TupleType (te, true)
        elif tName = "Microsoft.FSharp.Core.FSharpFunc`2" then
            match ta with
            | [a; r] -> FSharpFuncType(a, r)
            | _ -> failwith "impossible"
        elif tName = "Microsoft.FSharp.Core.Unit" || tName = "System.Void" then
            VoidType
        else
            GenericType td ta

    member this.ReadType (x: ITypeSymbol) : Type =
        if isNull x then VoidType else
        match x.TypeKind with
        | TypeKind.Array ->
            let t = x :?> IArrayTypeSymbol
            ArrayType (this.ReadType t.ElementType, t.Rank)
        | TypeKind.Class
        | TypeKind.Struct
        | TypeKind.Error
        | TypeKind.Enum
        | TypeKind.Delegate
        | TypeKind.Interface ->
            let t = x :?> INamedTypeSymbol 
            this.RecognizeNamedType t
        | TypeKind.Dynamic ->
            dynTyp
        | TypeKind.TypeParameter ->
            let t = x :?> ITypeParameterSymbol 
            let t = match t.ReducedFrom with null -> t | t -> t
            match t.TypeParameterKind with
            | TypeParameterKind.Method ->
                TypeParameter (t.Ordinal + outerTypeParameterCount t.DeclaringMethod)
            | TypeParameterKind.Type ->
                TypeParameter (t.Ordinal + Seq.length (allTypeParameters t.DeclaringType.ContainingType))
            | _ -> errf x "Unexpected TypeParameterKind"
        | _ ->
            errf x "transformType: typekind %O not suppported" x.TypeKind

    member this.ReadAsyncReturnKind (x: IMethodSymbol) =
        if x.ReturnsVoid then
            Continuation.ReturnsVoid
        elif (x.ReturnType :?> INamedTypeSymbol).IsGenericType then
            Continuation.ReturnsResultTask
        else Continuation.ReturnsTask

    /// The result of an async method may be a thenable value at runtime (a task, a promise, or an unknown type),
    /// which JavaScript promise resolution would unwrap
    member this.AsyncResultMayBeThenable (x: IMethodSymbol) =
        match x.ReturnType with
        | :? INamedTypeSymbol as t when t.IsGenericType && t.TypeArguments.Length = 1 ->
            let r = t.TypeArguments[0]
            match r.TypeKind with
            | TypeKind.TypeParameter | TypeKind.Dynamic | TypeKind.Interface -> true
            | _ ->
                r.SpecialType = SpecialType.System_Object
                || (not (isNull r.ContainingNamespace)
                    && (let ns = r.ContainingNamespace.ToDisplayString()
                        (ns = "System.Threading.Tasks" && (r.Name = "Task" || r.Name = "ValueTask"))
                        || (ns = "WebSharper.JavaScript" && r.Name = "Promise")))
        | _ -> false

    member this.ReadMethod (x: IMethodSymbol) =
        let x  = x.OriginalDefinition
        Hashed {
            MethodName = x.Name
            Parameters = this.ReadParameterTypes x
            ReturnType = x.ReturnType |> this.ReadType
            Generics = x.Arity
        }
        |> comp.ResolveProxySignature

    member this.ReadGenericMethod (x: IMethodSymbol) =
        let ma = x.TypeArguments |> Seq.map this.ReadType |> List.ofSeq
        Generic (this.ReadMethod x) ma

    member this.ReadConstructor (x: IMethodSymbol) =
        let x  = x.OriginalDefinition
        Hashed {
            CtorParameters = this.ReadParameterTypes x
        }
        |> comp.ResolveProxySignature

    member this.ReadMember (x: IMethodSymbol) =
        let name = x.Name
        match name with
        | ".ctor" ->
            Member.Constructor <| Hashed {
                CtorParameters = this.ReadParameterTypes x
            }
        | ".cctor" -> Member.StaticConstructor
        | _ ->
            let getMeth (x: IMethodSymbol) =
                Hashed {
                    MethodName = x.Name
                    Parameters = this.ReadParameterTypes x
                    ReturnType = x.ReturnType |> this.ReadType
                    Generics = x.Arity
                }
            if x.IsOverride then
                let rec getOrig (x: IMethodSymbol) =
                    let o = x.OverriddenMethod.OriginalDefinition
                    if o.IsOverride && not (isNull o.OverriddenMethod) then
                        getOrig o
                    else
                        o
                let o = getOrig x
                Member.Override(this.ReadNamedTypeDefinition o.ContainingType, getMeth o)
            elif x.IsVirtual then
                let o = x.OriginalDefinition                                        
                Member.Override(this.ReadNamedTypeDefinition o.ContainingType, getMeth o)
            elif x.ExplicitInterfaceImplementations.Length > 0 then
                let o = x.ExplicitInterfaceImplementations.[0].OriginalDefinition
                Member.Implementation(this.ReadNamedTypeDefinition o.ContainingType, getMeth o)
            else
                let o = x.OriginalDefinition
                Member.Method (not o.IsStatic, getMeth o)
        |> comp.ResolveProxySignature

    /// Checks if the property is an auto-property compiled to a JavaScript field alone. Set for the types being compiled.
    member this.IsFieldProperty
        with get() = isFieldProperty
        and set f = isFieldProperty <- f

    member this.ReadMemberImpl (x: IMethodSymbol) =
        getMeth x.OriginalDefinition    

    member this.ReadParameter (x: IParameterSymbol) : CSharpParameter =
        let typ = this.ReadType x.Type
        let defValue = 
            if x.HasExplicitDefaultValue then 
                if isNull x.ExplicitDefaultValue && x.Type.IsValueType then
                    // `default` of a struct
                    Some (DefaultValueOf typ)
                else
                    Some (ReadLiteral x.ExplicitDefaultValue |> Value) 
            elif x.IsOptional then
                Some (DefaultValueOf typ)
            elif x.IsParams then
                Some (NewArray [])
            else None

        let id = Id.New(x.Name, opt = Option.isSome defValue)
        {
            ParameterId = id
            Symbol = x
            DefaultValue = defValue
            Type = typ
            RefOrOut = x.RefKind <> RefKind.None
        }

    member this.ReadParameters (x: IMethodSymbol) =
        x.Parameters |> Seq.map this.ReadParameter |> List.ofSeq   

    member this.ReadParameterType (x: IParameterSymbol) =
        if x.RefKind = RefKind.None then
            this.ReadType x.Type 
        else ByRefType (this.ReadType x.Type)   

    member this.ReadParameterTypes (x: IMethodSymbol) =
        x.Parameters |> Seq.map this.ReadParameterType |> List.ofSeq   
  
    member this.AttributeReader = attrReader

type Environment =
    {
        SemanticModel : SemanticModel 
        Vars : IDictionary<ILocalSymbol, Id>
        This : option<Id>
        Parameters : IDictionary<IParameterSymbol, Id * bool>
        Labels : IDictionary<ILabelSymbol, Id>
        JumpLabels : IDictionary<ILabelSymbol, Id * Id>
        LocalFunctions : IDictionary<IMethodSymbol, Id>
        Caught : option<Id>
        Conditional : option<Id>
        Initializing : option<Id>
        Compilation : WebSharper.Compiler.Compilation
        SymbolReader : SymbolReader
        RangeVars : IDictionary<IRangeVariableSymbol, Id * option<int>>
        BackingField : option<IFieldSymbol>
    }
    static member New(model, comp, sr, thisVar, backingField) = 
        { 
            SemanticModel = model
            Vars = Dictionary()
            This = thisVar
            Parameters = Dictionary()
            Labels = Dictionary()
            JumpLabels = Dictionary()
            LocalFunctions = Dictionary()
            Caught = None
            Conditional = None
            Initializing = None
            Compilation = comp
            SymbolReader = sr
            RangeVars = Dictionary()
            BackingField = backingField
        }      

    member this.GetLabelId(symbol) =
        match this.Labels.TryGetValue(symbol) with
        | true, id -> id
        | _ ->
            let id = Id.New(symbol.Name)           
            this.Labels.Add(symbol, id)
            id

    member this.GetLocalFunctionId(symbol: IMethodSymbol) =
        // a call to a generic local function refers to the constructed function
        let symbol = symbol.OriginalDefinition
        match this.LocalFunctions.TryGetValue(symbol) with
        | true, id -> id
        | _ ->
            let id = Id.New(symbol.Name, mut = false)           
            this.LocalFunctions.Add(symbol, id)
            id

    member this.GetJumpLabels(symbol: ILabelSymbol) =
        match this.JumpLabels.TryGetValue(symbol) with
        | true, labels -> labels
        | _ ->
            let labels = Id.New(symbol.Name + "$break"), Id.New(symbol.Name + "$continue")
            this.JumpLabels.Add(symbol, labels)
            labels

    member this.WithCaught(c) =
        { this with Caught = Some c }

    member this.WithConditional(c) =
        { this with Conditional = Some c }

    member this.WithInitializing(i) =
        { this with Initializing = Some i }

    member this.WithNotInitializing() =
        { this with Initializing = None }

module Definitions =
    let DefaultRecordBaseCall =
        NonGeneric Definitions.Obj,
        ConstructorInfo.Default(),
        ([] : list<Expression>),
        (id : Expression -> Expression)

    let IDisposable =
        TypeDefinition {
            Assembly = "netstandard"
            FullName = "System.IDisposable"
        }

    let IDisposableDispose =
        Method {
            MethodName = "Dispose"
            Parameters = []
            ReturnType = VoidType
            Generics = 0
        }

    let IAsyncDisposable =
        TypeDefinition {
            Assembly = "netstandard"
            FullName = "System.IAsyncDisposable"
        }

    let ValueTask =
        TypeDefinition {
            Assembly = "netstandard"
            FullName = "System.Threading.Tasks.ValueTask"
        }

    let IAsyncDisposableDisposeAsync =
        Method {
            MethodName = "DisposeAsync"
            Parameters = []
            ReturnType = NonGenericType ValueTask
            Generics = 0
        }

    let SeqModule =
        TypeDefinition {
            Assembly = "FSharp.Core"
            FullName = "Microsoft.FSharp.Collections.SeqModule"
        }

    let SeqType =
        TypeDefinition {
            Assembly = "netstandard"
            FullName = "System.Collections.Generic.IEnumerable`1"
        }

    let SeqIter =
        Method {
            MethodName = "Iterate"
            Parameters = [ FSharpFuncType(TypeParameter 0, VoidType); GenericType SeqType [TypeParameter 0] ] 
            ReturnType = VoidType
            Generics = 1
        }

    let SeqLength =
        Method {
            MethodName = "Length"
            Parameters = [ GenericType SeqType [TypeParameter 0] ] 
            ReturnType = NonGenericType Definitions.Int
            Generics = 1
        }

    let ReadOnlySpanType =
        TypeDefinition {
            Assembly = "netstandard"
            FullName = "System.ReadOnlySpan`1"
        }

/// The assembly of a .NET library type, WebSharper translates these with proxies
let private isLibraryAssembly (a: IAssemblySymbol) =
    not (isNull a) &&
        match a.Name with
        | "netstandard" | "mscorlib" | "System.Runtime" | "System.Private.CoreLib" | "FSharp.Core" -> true
        | n -> n.StartsWith "System."

/// A struct with fields that can change: its values are copied when assigned, like in .NET.
/// Value tuples and library structs are not included.
let rec isMutableStruct (t: ITypeSymbol) =
    not (isNull t) && t.TypeKind = TypeKind.Struct && not t.IsReadOnly && not t.IsTupleType
    && not (isLibraryAssembly t.ContainingAssembly)
    && t.GetMembers() |> Seq.exists (function
        | :? IFieldSymbol as f -> not f.IsStatic && not f.IsReadOnly && not f.IsConst
        | _ -> false)

/// The expression gives a new struct value, which does not need copying
let rec isNewStructValue (node: ExpressionSyntax) =
    match node with
    | :? ParenthesizedExpressionSyntax as p -> isNewStructValue p.Expression
    | :? BaseObjectCreationExpressionSyntax
    | :? DefaultExpressionSyntax
    | :? LiteralExpressionSyntax
    | :? WithExpressionSyntax
    | :? TupleExpressionSyntax
    | :? InvocationExpressionSyntax -> true
    | :? ConditionalExpressionSyntax as c -> isNewStructValue c.WhenTrue && isNewStructValue c.WhenFalse
    | _ -> false

/// Index of a value tuple element (named, or Item1, Item2, ...) in the array of the tuple
let tupleElementIndex (f: IFieldSymbol) =
    match f.ContainingType.TupleElements |> Seq.tryFindIndex (fun e -> SymbolEqualityComparer.Default.Equals(e, f)) with
    | Some i -> Some i
    | None ->
        if f.Name.StartsWith "Item" then
            match System.Int32.TryParse(f.Name.Substring 4) with
            | true, i when i >= 1 -> Some (i - 1)
            | _ -> None
        else None

/// The local or parameter at the root of a value tuple element access (`t.Item1`, `t.a.b`)
let rec private tupleElementRoot (model: SemanticModel) (e: ExpressionSyntax) : ISymbol =
    match e with
    | :? ParenthesizedExpressionSyntax as p -> tupleElementRoot model p.Expression
    | :? MemberAccessExpressionSyntax as m ->
        match model.GetSymbolInfo(m).Symbol with
        | :? IFieldSymbol as f when f.ContainingType.IsTupleType ->
            match m.Expression with
            | :? IdentifierNameSyntax as i -> model.GetSymbolInfo(i).Symbol
            | inner -> tupleElementRoot model inner
        | _ -> null
    | _ -> null

let private mutatedTupleVarCache = System.Runtime.CompilerServices.ConditionalWeakTable<ISymbol, obj>()

/// A local or parameter of a value tuple type that has elements changed in place (assigned, incremented,
/// passed by reference) or is passed by reference itself, in the member that declares it.
/// Values stored into and read from these variables are copied, other tuples are shared, as only
/// changes in place could show the difference.
let isMutatedTupleVar (model: SemanticModel) (s: ISymbol) =
    let typ =
        match s with
        | :? ILocalSymbol as l when not l.IsRef -> l.Type
        | :? IParameterSymbol as p when p.RefKind = RefKind.None -> p.Type
        | _ -> null
    if isNull typ || not typ.IsTupleType || s.DeclaringSyntaxReferences.Length = 0 then false else
    let compute (s: ISymbol) =
        let decl = s.DeclaringSyntaxReferences[0].GetSyntax()
        let scope =
            match decl.FirstAncestorOrSelf<MemberDeclarationSyntax>() with
            | null -> decl.SyntaxTree.GetRoot()
            | m -> m :> SyntaxNode
        let isS (x: ISymbol) = not (isNull x) && SymbolEqualityComparer.Default.Equals(x, s)
        let isTarget (e: ExpressionSyntax) =
            isS (tupleElementRoot model e)
        let isRefToVar (e: ExpressionSyntax) =
            match e with
            | :? IdentifierNameSyntax as i -> isS (model.GetSymbolInfo(i).Symbol)
            | _ -> isTarget e
        let rec isAssignTarget (e: ExpressionSyntax) =
            match e with
            | :? TupleExpressionSyntax as t -> t.Arguments |> Seq.exists (fun a -> isAssignTarget a.Expression)
            | _ -> isTarget e
        let res =
            model.SyntaxTree = decl.SyntaxTree &&
            scope.DescendantNodes() |> Seq.exists (fun n ->
                match n with
                | :? AssignmentExpressionSyntax as a -> isAssignTarget a.Left
                | :? PrefixUnaryExpressionSyntax as u ->
                    (u.IsKind SyntaxKind.PreIncrementExpression || u.IsKind SyntaxKind.PreDecrementExpression) && isTarget u.Operand
                | :? PostfixUnaryExpressionSyntax as u ->
                    (u.IsKind SyntaxKind.PostIncrementExpression || u.IsKind SyntaxKind.PostDecrementExpression) && isTarget u.Operand
                | :? ArgumentSyntax as a ->
                    (a.RefKindKeyword.IsKind SyntaxKind.RefKeyword || a.RefKindKeyword.IsKind SyntaxKind.OutKeyword) && isRefToVar a.Expression
                | :? RefExpressionSyntax as r -> isRefToVar r.Expression
                | _ -> false
            )
        res
    unbox<bool> (mutatedTupleVarCache.GetValue(s, System.Runtime.CompilerServices.ConditionalWeakTable<ISymbol, obj>.CreateValueCallback(fun s -> box (compute s))))

/// The `Deconstruct` methods called for a value and its parts, null for tuples
type Deconstruction =
    {
        Method : IMethodSymbol
        Nested : int -> Deconstruction option
    }

    static member OfInfo(info: DeconstructionInfo) =
        {
            Method = info.Method
            Nested = fun i ->
                if not info.Nested.IsDefault && i < info.Nested.Length then Some (Deconstruction.OfInfo info.Nested[i]) else None
        }

    static member OfPattern(pattern: IPatternOperation) =
        match pattern with
        | :? IRecursivePatternOperation as p ->
            Some {
                Method = match p.DeconstructSymbol with :? IMethodSymbol as m -> m | _ -> null
                Nested = fun i ->
                    if i < p.DeconstructionSubpatterns.Length then Deconstruction.OfPattern p.DeconstructionSubpatterns[i] else None
            }
        | _ -> None

type RoslynTransformer(env: Environment) = 
    let getConstantValueOfExpression x =
        env.SemanticModel.GetConstantValue(x).Value
        |> ReadLiteral 
        |> Value

    let getConstantValueOfExpressionOpt x =
        if env.SemanticModel.GetConstantValue(x).HasValue then
            Some (getConstantValueOfExpression x)
        else None

    /// the value of a constant pattern or label compared to a decimal, also when written as an integer
    let decimalConstantOpt (x: ExpressionSyntax) =
        let t = env.SemanticModel.GetTypeInfo(x).ConvertedType
        let c = env.SemanticModel.GetConstantValue(x)
        if isNull t || t.SpecialType <> SpecialType.System_Decimal || not c.HasValue then None else
        match c.Value with
        | :? char as v -> Some (Value (Decimal (decimal (int v))))
        | v -> Some (Value (Decimal (System.Convert.ToDecimal v)))

    let isNullableDecimal (t: ITypeSymbol) =
        match t with
        | :? INamedTypeSymbol as t ->
            t.OriginalDefinition.SpecialType = SpecialType.System_Nullable_T
            && t.TypeArguments.[0].SpecialType = SpecialType.System_Decimal
        | _ -> false

    /// An operator on decimals with decimal? operands: null if any of them is null, comparisons are then false
    let liftDecimalOperator kind left right call =
        let l = Id.New(mut = false)
        let r = Id.New(mut = false)
        let hasNull = (Var l ^== Value Null) ^|| (Var r ^== Value Null)
        let body =
            match kind with
            | BinaryExpressionKind.EqualsExpression -> Macros.UncheckedEquals (Var l) (Var r)
            | BinaryExpressionKind.NotEqualsExpression -> Unary(UnaryOperator.``!``, Macros.UncheckedEquals (Var l) (Var r))
            | BinaryExpressionKind.LessThanExpression
            | BinaryExpressionKind.LessThanOrEqualExpression
            | BinaryExpressionKind.GreaterThanExpression
            | BinaryExpressionKind.GreaterThanOrEqualExpression -> Conditional(hasNull, Value (Bool false), call (Var l) (Var r))
            | _ -> Conditional(hasNull, Value Null, call (Var l) (Var r))
        Let(l, left, Let(r, right, body))

    let liftDecimalUnary operand call =
        let v = Id.New(mut = false)
        Let(v, operand, Conditional(Var v ^== Value Null, Value Null, call (Var v)))

    let sr = env.SymbolReader

    let fixNonTrailingNamedArguments (argumentList : list<int option * Expression>) =
        let isNotNamed (iOpt, _) = Option.isNone iOpt 
        let lastNonNamedIndex = 
            argumentList |> List.tryFindIndexBack isNotNamed
        match lastNonNamedIndex with
        | None -> argumentList 
        | Some l -> 
            if argumentList |> List.forall isNotNamed then
                argumentList
            else
                argumentList |> List.mapi (fun i a ->
                    if i < l then None, snd a else a
                )
    
    /// Value of a `params` parameter from the separately passed items
    let paramCollection (typ: ITypeSymbol) items =
        match typ with
        | :? INamedTypeSymbol as t when t.TypeKind = TypeKind.Class ->
            let ctor = t.InstanceConstructors |> Seq.tryFind (fun c -> c.Parameters.Length = 0)
            match ctor, t.GetMembers("Add").OfType<IMethodSymbol>() |> List.ofSeq with
            | Some ctor, [ add ] ->
                let coll = Id.New(mut = false)
                let collType = sr.ReadNamedType t
                Let(coll, Ctor(collType, sr.ReadConstructor ctor, []),
                    Sequential [
                        for i in items do
                            Call(Some (Var coll), collType, sr.ReadGenericMethod add, [ i ])
                        Var coll
                    ])
            | _ -> NewArray items
        | _ -> NewArray items

    /// Joins the items passed separately to a `params` parameter. Roslyn tells if the call passes items or the collection.
    let fixParamArray (symbol: IMethodSymbol) (node: SyntaxNode) argumentList =
        let last = symbol.Parameters.Length - 1
        if last < 0 || not symbol.Parameters[last].IsParams then argumentList else
        let boundArguments =
            match env.SemanticModel.GetOperation(node) with
            | :? IInvocationOperation as op -> op.Arguments
            | :? IObjectCreationOperation as op -> op.Arguments
            | _ -> System.Collections.Immutable.ImmutableArray.Empty
        let passesItems =
            boundArguments |> Seq.exists (fun a ->
                a.ArgumentKind = ArgumentKind.ParamArray || a.ArgumentKind = ArgumentKind.ParamCollection)
        let collection items = paramCollection symbol.Parameters[last].Type items
        if not passesItems then
            argumentList
        elif argumentList |> List.forall (fst >> Option.isNone) then
            // when optional parameters are omitted too, the method creates the empty collection
            if List.length argumentList < last then argumentList else
            let normal, items = argumentList |> List.splitAt last
            normal @ [ None, collection (List.map snd items) ]
        else
            argumentList |> List.map (fun (i, v) -> i, if i = Some last then collection [ v ] else v)

    let readReorderedParams args =
        if args |> List.forall (fst >> Option.isNone) then [], args |> List.map snd else
        let needsParamReorder =
            args |> List.fold (fun bo (i, _) ->
                bo |> Option.bind (fun b -> 
                    match i with
                    | None -> Some 0
                    | Some i -> if i < b then None else Some i    
                )   
            ) (Some 0)
            |> Option.isNone
        let lastIndex = args |> Seq.choose fst |> Seq.max 
        let argsWithIndexes =
            args |> List.mapi (fun i (j, e) -> i, defaultArg j i, e, Id.New())
        if needsParamReorder then
            let byOrdinal = argsWithIndexes |> Seq.map (fun (_, i, _, v) -> i, v) |> Map.ofSeq
            let inOrder = argsWithIndexes |> List.sortBy (fun (_, i, _, _) -> i) |> List.map (fun (_, _, e, v) -> v, e)
            let fargs = 
                List.init (lastIndex + 1) (fun i ->
                    match byOrdinal |> Map.tryFind i with
                    | Some v -> Var v
                    | _ -> Undefined
                ) 
            inOrder, fargs
        else 
            let byOrdinal = argsWithIndexes |> Seq.map (fun (_, i, e, _) -> i, e) |> Map.ofSeq
            let fargs =
                List.init (lastIndex + 1) (fun i ->
                    match byOrdinal |> Map.tryFind i with
                    | Some e -> e
                    | _ -> Undefined
                ) 
            [], fargs
        
    let createRef (e: Expression) =
        match IgnoreExprSourcePos e with
        | Var v ->
            MakeRef e (fun value -> VarSet(v, value)) v.VarType
        | NewVar (v, Undefined) -> // out var
            Sequential [ e; MakeRef (Var v) (fun value -> VarSet(v, value)) v.VarType ]
        | Undefined -> // out _ (discard): a reference that drops what is written to it
            MakeRef e (fun value -> Void value) None
        | ItemGet(o, i, _) ->
            let ov = Id.New ()
            let iv = Id.New ()
            Let (ov, o, Let(iv, i, MakeRef (ItemGet(Var ov, Var iv, NoSideEffect)) (fun value -> ItemSet(Var ov, Var iv, value)) None))
        | FieldGet(o, t, f) ->
            match o with
            | Some o ->
                let ov = Id.New ()
                Let (ov, o, MakeRef (FieldGet(Some (Var ov), t, f)) (fun value -> FieldSet(Some (Var ov), t, f, value)) None)     
            | _ ->
                MakeRef e (fun value -> FieldSet(None, t, f, value)) None 
        | Application(ItemGet (r, Value (String "get"), _), [], _) ->
            r
        | Call (thisOpt, typ, getter, args) ->
            MakeRef e (fun value -> (Call (thisOpt, typ, setterOf getter, args @ [value]))) (Some getter.Entity.Value.ReturnType)
        | e -> failwithf "ref argument or expression has unexpected form: %s" (Debug.PrintExpression e)     

    let setterOf (getter : Concrete<Method>) =
        let m = getter.Entity.Value
        if not (m.MethodName.StartsWith "get_") then
            failwithf "Invalid getter method: %s" m.MethodName
        { getter with
            Entity = 
                Method {
                    MethodName = "set" + m.MethodName.[3 ..]
                    ReturnType = VoidType
                    Parameters = m.Parameters @ [ m.ReturnType ]
                    Generics = m.Generics
                }
        }                

    let jsConcat expr args =
        Appl(ItemGet(expr, Value (String "concat"), Pure), args, Pure, None)

    let getExtensionOrigSymbol (symbol: IMethodSymbol) =
        match symbol.ReducedFrom with
        | null -> 
            match symbol.AssociatedExtensionImplementation with
            | null -> symbol
            | symbol -> symbol
        | symbol -> symbol
    
    let queryCall (symbol: IMethodSymbol) args =
        let qtyp = sr.ReadNamedType symbol.ContainingType
        let ma = symbol.TypeArguments |> Seq.map (sr.ReadType) |> List.ofSeq
        let meth = Generic (sr.ReadMethod (getExtensionOrigSymbol symbol)) ma
        Call (None, qtyp, meth, args)

    let getTypeAndMethod (symbol: IMethodSymbol) =
        let symbol =
            match symbol.OverriddenMethod with
            | null -> symbol
            | symbol -> symbol
        let eSymbol = getExtensionOrigSymbol symbol
        let typ = sr.ReadNamedType eSymbol.ContainingType
        let typeArguments =
            if isNull symbol.AssociatedExtensionImplementation then symbol.TypeArguments
            else eSymbol.TypeArguments
        let ma = 
            (typeArguments, eSymbol.TypeParameters)
            ||> Seq.map2 (fun a p -> if a.Equals p then dynTyp else sr.ReadType a) 
            |> List.ofSeq
        let meth = Generic (sr.ReadMethod eSymbol) ma
        typ, meth

    /// An override with a covariant return type is called as the overridden method: say the narrower type
    let withCovariantReturn (symbol: IMethodSymbol) (call: Expression) =
        match symbol.OverriddenMethod with
        | null -> call
        | o when SymbolEqualityComparer.Default.Equals(o.ReturnType, symbol.ReturnType) -> call
        | o -> Coerce(call, sr.ReadType o.ReturnType, sr.ReadType symbol.ReturnType)

    let call (symbol: IMethodSymbol) thisOpt args =
        let typ, meth = getTypeAndMethod symbol
        let res =
            if symbol <> getExtensionOrigSymbol symbol && not symbol.IsStatic then
                Call(None, typ, meth, Option.toList thisOpt @ args)
            else
                Call(thisOpt, typ, meth, args)
        withCovariantReturn symbol res

    let trLocalId (s: ILocalSymbol) = 
        let t = sr.ReadType(s.Type)
        // a ref local holds a reference object
        Id.New(s.Name, not s.IsConst, typ = (if s.IsRef then ByRefType t else t))

    let tryGetImplicitConversionMethod (fromType: ITypeSymbol) (toType: ITypeSymbol) =
        let conversion = env.SemanticModel.Compilation.ClassifyConversion(fromType, toType)
        let symbol = conversion.MethodSymbol
        if isNull symbol then 
            None
        else
            Some (getTypeAndMethod symbol)

    let getImplicitConversionMethod (fromType: ITypeSymbol) (toType: ITypeSymbol) =
        match tryGetImplicitConversionMethod fromType toType with
        | None ->
            failwith $"Failed to find implicit conversion method: {fromType.ToDisplayString()} to {toType.ToDisplayString()}"
        | Some res ->
            res

    member this.TransformIdentifierName (x: IdentifierNameData) : Expression =
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol
        let getTarget() =
            if symbol.IsStatic then None else
            match env.Initializing with
            | Some i -> Var i
            | _ -> Var env.This.Value
            |> Some
        match symbol with
        | :? ILocalSymbol as s -> 
            if s.IsRef then
                GetRef (Var env.Vars.[s])     
            else
                Var env.Vars.[s]
        | :? IParameterSymbol as p -> 
            match env.Parameters.TryGetValue p with
            | true, (v, false) -> Var v
            | true, (v, true) -> GetRef (Var v) 
            | _ ->
                FieldGet((getTarget()), sr.ReadNamedType p.ContainingType, "<" + p.Name + ">P")    
        | :? IRangeVariableSymbol as v ->
            match env.RangeVars.[v] with
            | v, None -> Var v
            | v, Some i -> ItemGet(Var v, Value (Int i), NoSideEffect)
        | :? IFieldSymbol as f -> FieldGet((getTarget()), sr.ReadNamedType f.ContainingType, f.Name) 
        | :? IEventSymbol as e -> FieldGet((getTarget()), sr.ReadNamedType e.ContainingType, e.Name)
        | :? IPropertySymbol as p ->
            call (getMethodOf p) (getTarget()) [] // TODO: indexed properties?
        | :? IMethodSymbol as m -> 
            let conv = env.SemanticModel.GetConversion(x.Node)
            if not conv.Exists || conv.IsIdentity then Var env.This.Value
            elif conv.IsMethodGroup then
                let typ, meth = getTypeAndMethod m
                NewDelegate(Some (Var env.This.Value), typ, meth)
            else failwithf "TransformIdentifierName: unhandled IMethodSymbol conversion: %A" conv 
        | :? IDiscardSymbol ->
            Undefined
        | null -> 
            err x.Node (sprintf "TransformIdentifierName: Symbol is null for identifier %s" (x.Node.ToFullString()))
        | _ -> 
            err x.Node (sprintf "TransformIdentifierName: Local variable not found, symbol type: %s" 
                (symbol.GetType().FullName))
                                                                                                                                                                                                                                                                                                                                                                                 
    member this.TransformExpression (x: ExpressionData) : Expression =
        try
            let expr =
                match x with
                | ExpressionData.Type                              x -> this.TransformType x
                | ExpressionData.InstanceExpression                x -> this.TransformInstanceExpression x
                | ExpressionData.AnonymousFunctionExpression       x -> this.TransformAnonymousFunctionExpression x
                | ExpressionData.ParenthesizedExpression           x -> this.TransformParenthesizedExpression x
                | ExpressionData.TupleExpression                   x -> this.TransformTupleExpression x
                | ExpressionData.PrefixUnaryExpression             x -> this.TransformPrefixUnaryExpression x
                | ExpressionData.AwaitExpression                   x -> this.TransformAwaitExpression x
                | ExpressionData.PostfixUnaryExpression            x -> this.TransformPostfixUnaryExpression x
                | ExpressionData.MemberAccessExpression            x -> this.TransformMemberAccessExpression x
                | ExpressionData.ConditionalAccessExpression       x -> this.TransformConditionalAccessExpression x
                | ExpressionData.MemberBindingExpression           x -> this.TransformMemberBindingExpression x
                | ExpressionData.ElementBindingExpression          x -> this.TransformElementBindingExpression x
                | ExpressionData.ImplicitElementAccess             x -> this.TransformImplicitElementAccess x
                | ExpressionData.BinaryExpression                  x -> this.TransformBinaryExpression x
                | ExpressionData.AssignmentExpression              x -> this.TransformAssignmentExpression x
                | ExpressionData.ConditionalExpression             x -> this.TransformConditionalExpression x
                | ExpressionData.LiteralExpression                 x -> this.TransformLiteralExpression x
                | ExpressionData.MakeRefExpression                 _ -> NotSupported "__makeref"
                | ExpressionData.RefTypeExpression                 _ -> NotSupported "__reftype"
                | ExpressionData.RefValueExpression                _ -> NotSupported "__refvalue"
                | ExpressionData.CheckedExpression                 x -> this.TransformCheckedExpression x
                | ExpressionData.DefaultExpression                 x -> this.TransformDefaultExpression x
                | ExpressionData.TypeOfExpression                  _ -> NotSupported "typeof"
                | ExpressionData.SizeOfExpression                  _ -> NotSupported "sizeof"
                | ExpressionData.InvocationExpression              x -> this.TransformInvocationExpression x
                | ExpressionData.ElementAccessExpression           x -> this.TransformElementAccessExpression x
                | ExpressionData.DeclarationExpression             x -> this.TransformDeclarationExpression x
                | ExpressionData.CastExpression                    x -> this.TransformCastExpression x
                | ExpressionData.RefExpression                     x -> this.TransformRefExpression x
                | ExpressionData.InitializerExpression             x -> this.TransformInitializerExpression x
                | ExpressionData.BaseObjectCreationExpression      x -> this.TransformBaseObjectCreationExpression x
                | ExpressionData.AnonymousObjectCreationExpression x -> this.TransformAnonymousObjectCreationExpression x
                | ExpressionData.ArrayCreationExpression           x -> this.TransformArrayCreationExpression x
                | ExpressionData.ImplicitArrayCreationExpression   x -> this.TransformImplicitArrayCreationExpression x
                | ExpressionData.ImplicitStackAllocArrayCreationExpression _
                | ExpressionData.StackAllocArrayCreationExpression _ -> NotSupported "stackalloc"
                | ExpressionData.QueryExpression                   x -> this.TransformQueryExpression x
                | ExpressionData.OmittedArraySizeExpression        _ -> failwith "not a general expression: OmittedArraySizeExpression"
                | ExpressionData.InterpolatedStringExpression      x -> this.TransformInterpolatedStringExpression x      
                | ExpressionData.IsPatternExpression               x -> this.TransformIsPatternExpression x
                | ExpressionData.ThrowExpression                   x -> this.TransformThrowExpression x      
                | ExpressionData.RangeExpression                   x -> this.TransformRangeExpression x      
                | ExpressionData.SwitchExpression                  x -> this.TransformSwitchExpression x      
                | ExpressionData.WithExpression                    x -> this.TransformWithExpression x      
                | ExpressionData.CollectionExpression              x -> this.TransformCollectionExpression x
                | ExpressionData.FieldExpression                   x -> this.TransformFieldExpression x
            let conversion = env.SemanticModel.GetConversion(x.Node)
            if conversion.IsUserDefined then
                let symbol = conversion.MethodSymbol
                let typ = sr.ReadNamedType symbol.ContainingType
                let ma = symbol.TypeArguments |> Seq.map (sr.ReadType) |> List.ofSeq
                let meth = Generic (sr.ReadMethod symbol) ma
                Call(None, typ, meth, [ expr ])
            elif conversion.IsUnion then
                let symbol = conversion.MethodSymbol
                let typ = sr.ReadNamedType symbol.ContainingType
                if symbol.MethodKind = MethodKind.Constructor then
                    Ctor(typ, sr.ReadConstructor symbol, [ expr ])
                else
                    call symbol None [ expr ]
            elif conversion.IsNumeric then
                let typInfo = env.SemanticModel.GetTypeInfo(x.Node)
                let fromTyp = typInfo.Type :?> INamedTypeSymbol |> sr.ReadNamedTypeDefinition
                let toTyp = typInfo.ConvertedType :?> INamedTypeSymbol |>  sr.ReadNamedTypeDefinition
                //let fromTyp = sr.ReadNamedTypeDefinition (conversion.MethodSymbol.Parameters.[0].Type :?> INamedTypeSymbol)
                //let toTyp = sr.ReadNamedTypeDefinition (conversion.MethodSymbol.ReturnType :?> INamedTypeSymbol)
                NumericConversion fromTyp toTyp expr
            elif conversion.IsBoxing then
                let t = env.SemanticModel.GetTypeInfo(x.Node).Type
                if isMutableStruct t && not (isNewStructValue x.Node) then this.CopyStruct(t, expr) else expr
            //elif conversion.IsImplicit then
            //    let typInfo = env.SemanticModel.GetTypeInfo(x.Node)
            //    let fromTyp = typInfo.Type |> sr.ReadType
            //    let toTyp = typInfo.ConvertedType |> sr.ReadType
            //    Coerce(expr, fromTyp, toTyp)
            else expr
        with e ->
            env.Compilation.AddError(Some (getSourcePos x.Node), WebSharper.Compiler.SourceError("Error while reading C# code: " + e.Message + " at " + e.StackTrace))
            errorPlaceholderWith ("Error while reading C# code: " + e.Message)

    member this.TransformType (x: TypeData) : _ =
        match x with
        | TypeData.Name                x -> this.TransformName x
        | TypeData.PredefinedType      x -> TODO x //this.TransformPredefinedType x
        | TypeData.ArrayType           x -> TODO x //this.TransformArrayType x
        | TypeData.PointerType         x -> TODO x //this.TransformPointerType x
        | TypeData.FunctionPointerType x -> TODO x //this.TransformFunctionPointerType x
        | TypeData.NullableType        x -> TODO x //this.TransformNullableType x
        | TypeData.TupleType           x -> TODO x //this.TransformTupleType x
        | TypeData.OmittedTypeArgument x -> TODO x //this.TransformOmittedTypeArgument x
        | TypeData.RefType             x -> TODO x //this.TransformRefType x
        | TypeData.ScopedType          x -> TODO x //this.TransformScopedType x

    member this.TransformName (x: NameData) : Expression =
        match x with
        | NameData.SimpleName         x -> this.TransformSimpleName x
        | NameData.QualifiedName      x -> TODO x //this.TransformQualifiedName x
        | NameData.AliasQualifiedName x -> TODO x //this.TransformAliasQualifiedName x

    member this.TransformSimpleName (x: SimpleNameData) : Expression =
        match x with
        | SimpleNameData.IdentifierName x -> this.TransformIdentifierName x |> withExprSourcePos x.Node
        | SimpleNameData.GenericName    x -> TODO x //this.TransformGenericName x

    /// A method taking an interpolated string handler, like `StringBuilder.Append(ref AppendInterpolatedStringHandler)`,
    /// is replaced by its overload taking a string, when there is one. Interpolated strings are translated to strings.
    member this.WithoutInterpolatedStringHandlers (symbol: IMethodSymbol, args: ArgumentListData) =
        if isNull symbol || symbol.IsGenericMethod then symbol else
        let isHandlerArgument (a: ArgumentData) =
            env.SemanticModel.GetConversion(a.Expression.Node).IsInterpolatedStringHandler
        if not (args.Arguments |> Seq.exists isHandlerArgument) then symbol else
        let isHandlerType (t: ITypeSymbol) =
            t.GetAttributes() |> Seq.exists (fun a -> not (isNull a.AttributeClass) && a.AttributeClass.Name = "InterpolatedStringHandlerAttribute")
        let ps = symbol.Parameters
        let candidates =
            let members =
                if isNull symbol.ReducedFrom then symbol.ContainingType.GetMembers(symbol.Name)
                else System.Collections.Immutable.ImmutableArray.Empty
            members |> Seq.tryPick (function
                | :? IMethodSymbol as m when
                        m.IsStatic = symbol.IsStatic && not m.IsGenericMethod && m.Parameters.Length = ps.Length
                        && Seq.forall2 (fun (p: IParameterSymbol) (q: IParameterSymbol) ->
                            if isHandlerType p.Type then
                                q.Type.SpecialType = SpecialType.System_String
                            else
                                SymbolEqualityComparer.Default.Equals(p.Type, q.Type) && p.RefKind = q.RefKind
                        ) ps m.Parameters
                        && ps |> Seq.exists (fun p -> isHandlerType p.Type) ->
                    Some m
                | _ -> None
            )
        defaultArg candidates symbol

    /// [| value0; name0; ... |] of an enum's members, and whether it has [Flags]
    member this.EnumTable (t: ITypeSymbol) : Expression * bool =
        let fields =
            t.GetMembers() |> Seq.choose (function
                | :? IFieldSymbol as f when f.HasConstantValue -> Some f
                | _ -> None)
        let table = NewArray [ for f in fields do yield Value (ReadLiteral f.ConstantValue); yield Value (String f.Name) ]
        let isFlags =
            t.GetAttributes() |> Seq.exists (fun a -> not (isNull a.AttributeClass) && a.AttributeClass.Name = "FlagsAttribute")
        table, isFlags

    member this.FormattingCall (name: string, parameters: Type list, returnType: Type, args: Expression list) =
        let formattingTy = TypeDefinition { Assembly = "WebSharper.StdLib"; FullName = "WebSharper.Formatting" }
        let m = Method { MethodName = name; Parameters = parameters; ReturnType = returnType; Generics = 0 }
        Call(None, NonGeneric formattingTy, NonGeneric m, args)

    /// Enum.ToString(): the member name, "A, B" for [Flags] combinations, otherwise the number
    member this.EnumToString (t: ITypeSymbol, e: Expression) =
        let table, isFlags = this.EnumTable t
        let objT = NonGenericType Definitions.Obj
        this.FormattingCall("FormatEnum", [ objT; ArrayType(objT, 1); NonGenericType Definitions.Bool ], NonGenericType Definitions.String,
            [ e; table; Value (Bool isFlags) ])

    /// ToString() of types whose JavaScript value has no ToString of its own (numbers, booleans, arrays and
    /// plain objects represent them), as .NET formats them; None for other types
    member this.KnownToString (t: ITypeSymbol, e: Expression) : Expression option =
        if isNull t then None else
        let fullName = t.OriginalDefinition.ToDisplayString()
        let fmt v = WebSharper.Core.Macros.formatValue v ""
        let withValue (f: Expression -> Expression) =
            let v = Id.New(mut = false)
            Let(v, e, f (Var v))
        match t.SpecialType with
        | SpecialType.System_Boolean -> Some (Conditional(e, Value (String "True"), Value (String "False")))
        | _ when t.TypeKind = TypeKind.Enum -> Some (this.EnumToString(t, e))
        | _ ->
        match fullName with
        | "System.TimeSpan" ->
            Some (this.FormattingCall("FormatTimeSpan", [ NonGenericType Definitions.Float ], NonGenericType Definitions.String, [ e ]))
        | "System.DateTime" ->
            Some (this.FormattingCall("FormatDateTime", [ NonGenericType Definitions.Float ], NonGenericType Definitions.String, [ e ]))
        | "System.DateOnly" ->
            Some (this.FormattingCall("FormatDateOnly", [ NonGenericType Definitions.Float ], NonGenericType Definitions.String, [ e ]))
        | "System.TimeOnly" ->
            Some (this.FormattingCall("FormatTimeOnly", [ NonGenericType Definitions.Float ], NonGenericType Definitions.String, [ e ]))
        | "System.Collections.Generic.KeyValuePair<TKey, TValue>" ->
            Some (withValue (fun v ->
                Value (String "[") ^+ fmt (ItemGet(v, Value (String "K"), Pure)) ^+ Value (String ", ")
                ^+ fmt (ItemGet(v, Value (String "V"), Pure)) ^+ Value (String "]")))
        | _ ->
        match t with
        | :? INamedTypeSymbol as nt when nt.IsAnonymousType ->
            // { X = 1, Y = y }: the properties in declaration order, each as .NET formats it
            let props = nt.GetMembers() |> Seq.choose (function :? IPropertySymbol as p -> Some p | _ -> None) |> List.ofSeq
            Some (withValue (fun v ->
                match props with
                | [] -> Value (String "{ }")
                | _ ->
                    let items =
                        props |> List.mapi (fun i p ->
                            let value, _ = this.InterpolationHoleToString(ItemGet(v, Value (String p.Name), Pure), p.Type)
                            Value (String ((if i = 0 then "{ " else ", ") + p.Name + " = ")) ^+ value)
                    (items |> List.reduce (^+)) ^+ Value (String " }")))
        | :? INamedTypeSymbol as nt when
                (nt.IsTupleType && nt.TupleElements.Length <= 7)
                || (fullName.StartsWith "System.Tuple<" && nt.TypeArguments.Length <= 7) ->
            let n = if nt.IsTupleType then nt.TupleElements.Length else nt.TypeArguments.Length
            Some (withValue (fun v ->
                let items = [ for i in 0 .. n - 1 -> fmt (ItemGet(v, Value (Int i), Pure)) ]
                match items with
                | [] -> Value (String "()")
                | _ -> Value (String "(") ^+ (items |> List.reduce (fun a b -> a ^+ Value (String ", ") ^+ b)) ^+ Value (String ")")))
        | _ -> None

    /// Enum.ToString() on a value of a known enum type, and the generic Enum methods (Parse<T>, TryParse<T>,
    /// GetValues<T>, GetNames<T>, IsDefined<T>), which need the enum's members at compile time
    member this.TryTransformEnumCall (x: InvocationExpressionData, symbol: IMethodSymbol, args: Expression list) : Expression option =
        let objT = NonGenericType Definitions.Obj
        let strT = NonGenericType Definitions.String
        let boolT = NonGenericType Definitions.Bool
        let isEnum (t: ITypeSymbol) = not (isNull t) && t.TypeKind = TypeKind.Enum
        let containing = symbol.ContainingType
        let isSystemEnum = not (isNull containing) && containing.ToDisplayString() = "System.Enum"
        let castTarget =
            if symbol.Name = "Cast" && symbol.IsGenericMethod && not (isNull containing)
                && containing.ToDisplayString() = "System.Linq.Enumerable" then
                let t = symbol.TypeArguments[0]
                match t.SpecialType with
                | SpecialType.System_Boolean | SpecialType.System_Byte | SpecialType.System_SByte
                | SpecialType.System_Int16 | SpecialType.System_UInt16 | SpecialType.System_Int32
                | SpecialType.System_UInt32 | SpecialType.System_Double | SpecialType.System_String -> Some t
                | _ when t.TypeKind = TypeKind.Class
                         && not (match t with :? INamedTypeSymbol as nt -> nt.IsGenericType | _ -> true)
                         && SymbolEqualityComparer.Default.Equals(t.ContainingAssembly, env.SemanticModel.Compilation.Assembly) -> Some t
                | _ -> None
            else None
        match castTarget, args with
        | Some t, [ source ] ->
            // Enumerable.Cast<T>: each item is type-checked, InvalidCastException like .NET
            let objT = NonGenericType Definitions.Obj
            let x = Id.New(mut = false)
            let test = Lambda([ x ], None, TypeCheck(Var x, sr.ReadType t))
            let m = Method { MethodName = "CastChecked"; Parameters = [ objT; objT; NonGenericType Definitions.String ]
                             ReturnType = objT; Generics = 0 }
            Some (Call(None, NonGeneric (sr.ReadNamedTypeDefinition containing), NonGeneric m,
                    [ source; test; Value (String (t.ToDisplayString())) ]))
        | _ ->
        if symbol.Name = "Equals" && symbol.Parameters.Length = 1 && not symbol.IsStatic
            && not (isNull containing) && containing.SpecialType = SpecialType.System_Object then
            // arrays don't override Equals: reference equality, like .NET
            match env.SemanticModel.GetOperation(x.Node) with
            | :? IInvocationOperation as op when
                    (let rec inst (o: IOperation) =
                        match o with
                        | :? IConversionOperation as c -> inst c.Operand
                        | null -> null
                        | o -> o.Type
                     let t = inst op.Instance
                     not (isNull t) && t.TypeKind = TypeKind.Array) ->
                Some (Binary(List.head args, BinaryOperator.``===``, List.item 1 args))
            | _ -> None
        elif symbol.Name = "ToString" && symbol.Parameters.Length = 0 && not symbol.IsStatic then
            let rec instanceType (o: IOperation) =
                match o with
                | :? IConversionOperation as c -> instanceType c.Operand
                | null -> null
                | o -> o.Type
            match env.SemanticModel.GetOperation(x.Node) with
            | :? IInvocationOperation as op -> this.KnownToString(instanceType op.Instance, List.head args)
            | _ -> None
        elif isSystemEnum && symbol.IsGenericMethod && symbol.TypeArguments.Length = 1 && isEnum symbol.TypeArguments[0] then
            let t = symbol.TypeArguments[0]
            let table, _ = this.EnumTable t
            let parse name s ignoreCase =
                this.FormattingCall(name, [ strT; ArrayType(objT, 1); boolT ], objT, [ s; table; ignoreCase ])
            let names () =
                t.GetMembers() |> Seq.choose (function :? IFieldSymbol as f when f.HasConstantValue -> Some f | _ -> None)
            match symbol.Name, args with
            | "Parse", [ s ] -> Some (parse "ParseEnum" s (Value (Bool false)))
            | "Parse", [ s; ic ] -> Some (parse "ParseEnum" s ic)
            | "TryParse", [ s; r ] | "TryParse", [ s; _; r ] ->
                let ic = match args with [ _; ic; _ ] -> ic | _ -> Value (Bool false)
                let v = Id.New(mut = false)
                // `out _` is a discard: nothing to set
                let set value = match IgnoreExprSourcePos r with Undefined -> [] | _ -> [ SetRef r value ]
                Some (Let(v, parse "TryParseEnum" s ic,
                        Conditional(Var v ^== Value Null,
                            Sequential (set (Value (Int 0)) @ [ Value (Bool false) ]),
                            Sequential (set (Var v) @ [ Value (Bool true) ]))))
            | "GetValues", [] -> Some (NewArray [ for f in names () -> Value (ReadLiteral f.ConstantValue) ])
            | "GetNames", [] -> Some (NewArray [ for f in names () -> Value (String f.Name) ])
            | "IsDefined", [ v ] ->
                let i = Id.New(mut = false)
                Some (Let(i, v, NewArray [ for f in names () -> Value (ReadLiteral f.ConstantValue) ]
                                |> fun arr -> Appl(ItemGet(arr, Value (String "includes"), Pure), [ Var i ], Pure, None)))
            | _ -> None
        else None

    member this.TransformInvocationExpression (x: InvocationExpressionData) : Expression =
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        let symbol = this.WithoutInterpolatedStringHandlers(symbol, x.ArgumentList)
        if isNull symbol then
            let isNameOf =
                match x.Expression with
                | ExpressionData.Type (TypeData.Name (NameData.SimpleName (SimpleNameData.IdentifierName i))) -> 
                    match i.Identifier with
                    | IdentifierNameIdentifier.IdentifierToken "nameof" -> true
                    | _ -> false
                | _ -> false
            if isNameOf then
                // nameof(A.B) is "B": Roslyn has the constant
                match env.SemanticModel.GetConstantValue(x.Node) with
                | c when c.HasValue -> Value (String (string c.Value))
                | _ ->
                let arg = x.ArgumentList.Arguments |> Seq.head
                Value (String (arg.Node.GetText().ToString()))
            else
                // for dynamic
                Appl(x.Expression |> this.TransformExpression, x.ArgumentList |> this.TransformArgumentList |> List.map snd, NonPure, None)
        else
        let eSymbol = getExtensionOrigSymbol symbol
        let typ, meth = getTypeAndMethod symbol
        let argumentList = x.ArgumentList |> this.TransformArgumentList
        // ordinals of the original method, including the `this` parameter of extension methods
        let callerInfo = this.CallerInfoArguments x.Node
        let argumentListWithParamsFix() = fixParamArray eSymbol x.Node argumentList @ callerInfo
        let argumentListWithThis =
            if symbol.MethodKind = MethodKind.LocalFunction then
                argumentListWithParamsFix()
            elif not symbol.IsStatic then
                if symbol <> eSymbol then
                    (fixParamArray eSymbol x.Node ((None, (x.Expression |> this.TransformExpression)) :: argumentList)
                    |> List.map (fun (i, e) -> i |> Option.map ((+) 1), e))
                    @ callerInfo
                else
                    (None, (x.Expression |> this.TransformExpression)) :: (argumentListWithParamsFix()
                    |> List.map (fun (i, e) -> i |> Option.map ((+) 1), e))
            else argumentListWithParamsFix()

        let tempVars, args = readReorderedParams argumentListWithThis

        match this.TryTransformEnumCall(x, symbol, args) with
        | Some e -> e |> List.foldBack (fun (v, e) b -> Let (v, e, b)) tempVars |> withExprSourcePos x.Node
        | None ->
        // IComparable<T>.CompareTo / IComparable.CompareTo: numbers, strings and dates have no CompareTo method in
        // JavaScript, so a call through the interface (generic code, `where T : IComparable<T>`) uses the runtime
        // comparison, which calls CompareTo on objects that have it
        let isComparableCompareTo =
            not symbol.IsStatic && symbol.Name = "CompareTo" && symbol.Parameters.Length = 1
            && (let t = symbol.ContainingType in
                not (isNull t) && t.TypeKind = TypeKind.Interface
                && t.ContainingNamespace.ToDisplayString() = "System"
                && (t.MetadataName = "IComparable`1" || t.MetadataName = "IComparable"))
        if isComparableCompareTo then
            let uncheckedCompare =
                Method {
                    MethodName = "Compare"
                    Parameters = [ TypeParameter 0; TypeParameter 0 ]
                    ReturnType = NonGenericType Definitions.Int
                    Generics = 1
                }
            let uncheckedMdl =
                TypeDefinition {
                    FullName = "Microsoft.FSharp.Core.Operators+Unchecked"
                    Assembly = "FSharp.Core"
                }
            Call(None, NonGeneric uncheckedMdl, Generic uncheckedCompare [ NonGenericType Definitions.Obj ], args)
        elif symbol.MethodKind = MethodKind.LocalFunction then
            let f = env.GetLocalFunctionId(symbol)
            Appl(Var f, args, NonPure, Some args.Length)
        elif symbol <> eSymbol || symbol.IsStatic then
            Call(None, typ, meth, args)
        else        
            Call(Some (List.head args), typ, meth, List.tail args) |> withCovariantReturn symbol
        |> fun call ->
            // a method returning by reference returns a reference object: read its value (`ref M()` takes the
            // reference back, see createRef)
            let call = if symbol.ReturnsByRef || symbol.ReturnsByRefReadonly then GetRef call else call
            // TryGetValue(key, out v) leaves `v` unset when the key is missing: give it default(V) like .NET
            // for value types whose default is not null (the proxies are generic, so they can't)
            let lastParam = if symbol.Parameters.Length = 0 then null else symbol.Parameters[symbol.Parameters.Length - 1]
            let outDefault =
                if symbol.Name <> "TryGetValue" || isNull lastParam || lastParam.RefKind <> RefKind.Out then None else
                match lastParam.Type.SpecialType with
                | SpecialType.System_Boolean -> Some (Value (Bool false))
                | SpecialType.System_Byte | SpecialType.System_SByte | SpecialType.System_Int16 | SpecialType.System_UInt16
                | SpecialType.System_Int32 | SpecialType.System_UInt32 | SpecialType.System_Double | SpecialType.System_Single
                | SpecialType.System_Char -> 
                    Some (if lastParam.Type.SpecialType = SpecialType.System_Char then Value (String "\000") else Value (Int 0))
                | SpecialType.System_Decimal -> Some (Value (Decimal 0m))
                | _ -> None
            match outDefault, List.tryLast args with
            | Some d, Some r when (match IgnoreExprSourcePos r with Undefined -> false | _ -> true) ->
                let ok = Id.New(mut = false)
                Let(ok, call, Sequential [ Conditional(Var ok, Undefined, SetRef r d); Var ok ])
            | _ -> call
        |> List.foldBack (fun (v, e) b -> Let (v, e, b)) tempVars
        |> withExprSourcePos x.Node

    /// Values of omitted arguments for parameters with a caller info attribute
    /// (CallerMemberName, CallerFilePath, CallerLineNumber, CallerArgumentExpression),
    /// as named arguments by parameter ordinal. Roslyn computes the values.
    member this.CallerInfoArguments (node: SyntaxNode) : list<int option * Expression> =
        let arguments =
            match env.SemanticModel.GetOperation(node) with
            | :? IInvocationOperation as op -> op.Arguments
            | :? IObjectCreationOperation as op -> op.Arguments
            | _ -> System.Collections.Immutable.ImmutableArray.Empty
        let isCallerInfo (p: IParameterSymbol) =
            p.GetAttributes() |> Seq.exists (fun a ->
                let c = a.AttributeClass
                not (isNull c) && c.ContainingNamespace.ToDisplayString() = "System.Runtime.CompilerServices"
                && (match c.Name with
                    | "CallerMemberNameAttribute" | "CallerFilePathAttribute"
                    | "CallerLineNumberAttribute" | "CallerArgumentExpressionAttribute" -> true
                    | _ -> false)
            )
        [
            for a in arguments do
                if a.ArgumentKind = ArgumentKind.DefaultValue && not (isNull a.Parameter)
                    && a.Value.ConstantValue.HasValue && isCallerInfo a.Parameter then
                    yield Some a.Parameter.Ordinal, Value (ReadLiteral a.Value.ConstantValue.Value)
        ]

    /// Body of an async lambda or local function: a native async function, or a state machine when needed
    member this.AsyncBody (symbol: IMethodSymbol, body: Statement) =
        match Continuation.asyncToNative (sr.ReadAsyncReturnKind symbol) (sr.AsyncResultMayBeThenable symbol) body with
        | Some b -> b
        | None ->
            let b = 
                body |> Continuation.addLastReturnIfNeeded Undefined
                |> Continuation.AwaitTransformer().TransformStatement 
                |> BreakStatement
                |> Continuation.FreeNestedGotos().TransformStatement
            let labels = Continuation.CollectLabels.Collect b
            Continuation.AsyncTransformer(labels, sr.ReadAsyncReturnKind symbol).TransformMethodBody(b)

    /// Body of a lambda or local function: iterators become generator functions or state machines like in methods,
    /// async bodies become native async functions or state machines,
    /// backward gotos are eliminated like in methods (forward ones become labeled breaks)
    member this.FunctionBody (symbol: IMethodSymbol, body: Statement) =
        let returnType = sr.ReadType symbol.ReturnType
        let parameters =
            symbol.Parameters |> Seq.choose (fun p ->
                match env.Parameters.TryGetValue(p) with
                | true, (id, _) -> Some id
                | _ -> None
            ) |> List.ofSeq
        match Continuation.iteratorBody returnType parameters body with
        // a local function has no signature in TypeScript output: say the type of the sequence
        | Some (Return b) -> Return (Coerce(b, NonGenericType Definitions.Obj, returnType))
        | Some b -> b
        | None ->
        if symbol.IsAsync then this.AsyncBody(symbol, body) else
        let b = body |> Scoping.forwardGotosToBreaks
        if Continuation.HasGotos.Check b then
            b |> Scoping.fix |> Continuation.eliminateGotos
        else b

    /// Copies a value of a mutable struct type: a shallow clone, and copies of the nested mutable
    /// struct values in fields that can be changed in place (explicit fields that are not readonly)
    member this.CopyStruct (t: ITypeSymbol, e: Expression) : Expression =
        let nested =
            t.GetMembers() |> Seq.choose (function
                | :? IFieldSymbol as f when not f.IsStatic && not f.IsReadOnly && not f.IsConst && not f.IsImplicitlyDeclared && isMutableStruct f.Type -> Some f
                | _ -> None
            ) |> List.ofSeq
        let c = JSRuntime.Clone e
        if List.isEmpty nested then c else
        let v = Id.New("$c", mut = false)
        let td = sr.ReadNamedType (t :?> INamedTypeSymbol)
        Let (v, c,
            Sequential [
                for f in nested ->
                    FieldSet(Some (Var v), td, f.Name, this.CopyStruct(f.Type, FieldGet(Some (Var v), td, f.Name)))
                yield Var v
            ]
        )

    /// Copies a value tuple (an array), and the nested tuples and mutable structs in it
    member this.CopyTuple (t: ITypeSymbol, e: Expression) : Expression =
        let elements = (t :?> INamedTypeSymbol).TupleElements
        if elements |> Seq.exists (fun f -> f.Type.IsTupleType || isMutableStruct f.Type) then
            let v = Id.New("$t", mut = false)
            Let (v, e,
                NewArray [
                    for i, f in Seq.indexed elements ->
                        let item = ItemGet(Var v, Value (Int i), NoSideEffect)
                        if f.Type.IsTupleType then this.CopyTuple(f.Type, item)
                        elif isMutableStruct f.Type then this.CopyStruct(f.Type, item)
                        else item
                ]
            )
        else
            let copy = Appl(ItemGet(e, Value (String "slice"), NonPure), [], NonPure, Some 0)
            // `slice()` is typed as an array in TypeScript: assert the tuple type, when it names no type parameter
            // that could be out of scope
            let rec isClosed (t: ITypeSymbol) =
                match t with
                | :? ITypeParameterSymbol -> false
                | :? INamedTypeSymbol as n -> n.TypeArguments |> Seq.forall isClosed
                | :? IArrayTypeSymbol as a -> isClosed a.ElementType
                | _ -> true
            if isClosed t then Coerce(copy, NonGenericType Definitions.Obj, sr.ReadType t) else copy

    /// The expression reads a tuple variable that is changed in place
    member this.ReadsMutatedTuple (node: ExpressionSyntax) =
        match node with
        | :? ParenthesizedExpressionSyntax as p -> this.ReadsMutatedTuple p.Expression
        | :? IdentifierNameSyntax as i -> isMutatedTupleVar env.SemanticModel (env.SemanticModel.GetSymbolInfo(i).Symbol)
        | _ -> false

    /// Copies a value of a mutable struct type that is stored into a variable, field, array element or parameter,
    /// returned or boxed, unless the expression gives a new value anyway.
    /// Tuples are copied when read from a variable that is changed in place.
    member this.CopyIfMutableStruct (node: ExpressionSyntax) (e: Expression) : Expression =
        let info = env.SemanticModel.GetTypeInfo(node)
        let t = if isNull info.ConvertedType then info.Type else info.ConvertedType
        if isNull t || isNewStructValue node then e
        elif t.IsTupleType then
            if this.ReadsMutatedTuple node then this.CopyTuple(t, e) else e
        elif isMutableStruct t then this.CopyStruct(t, e)
        else e

    /// Copies a tuple stored into a variable that is changed in place, if it was not copied already
    member this.CopyIntoMutatedTuple (target: ISymbol, node: ExpressionSyntax, e: Expression) : Expression =
        if not (isNull target) && isMutatedTupleVar env.SemanticModel target
            && not (isNewStructValue node) && not (this.ReadsMutatedTuple node) then
            let t = match target with :? ILocalSymbol as l -> l.Type | :? IParameterSymbol as p -> p.Type | _ -> null
            this.CopyTuple(t, e)
        else e

    /// A parameter of tuple type changed in place gets its own copy of the argument
    member this.WithTupleParameterCopies (ps: seq<IParameterSymbol>, body: Statement) =
        let copies =
            [
                for p in ps do
                    if isMutatedTupleVar env.SemanticModel p then
                        match env.Parameters.TryGetValue(p) with
                        | true, (id, _) -> yield ExprStatement (VarSet(id, this.CopyTuple(p.Type, Var id)))
                        | _ -> ()
            ]
        if List.isEmpty copies then body else CombineStatements (copies @ [ body ])

    member this.TransformBoundArgumentValue (value: IOperation) : Expression =
        if value.IsImplicit && value.ConstantValue.HasValue then
            ReadLiteral value.ConstantValue.Value |> Value
        else
            match value with
            | :? IArrayCreationOperation as array when value.IsImplicit ->
                array.Initializer.ElementValues |> Seq.map this.TransformBoundArgumentValue |> List.ofSeq |> NewArray
            | :? IConversionOperation as conversion when value.IsImplicit && not (value.Syntax :? ExpressionSyntax) ->
                this.TransformBoundArgumentValue conversion.Operand
            | _ ->
                match value.Syntax with
                | :? ExpressionSyntax as expression -> this.TransformExpression (ExpressionData.FromNode expression)
                | _ -> failwithf "Unexpected bound argument: %O" value.Kind

    member this.ReadIndexerTarget (node: ExpressionSyntax, expression) =
        let operation = env.SemanticModel.GetOperation(node) :?> IPropertyReferenceOperation
        let bindings = ResizeArray<Id * Expression>()
        let cache expression =
            let id = Id.New(mut = false)
            bindings.Add(id, expression)
            Var id
        let target = cache expression
        let arguments =
            operation.Arguments |> Seq.map (fun argument ->
                let expression = this.TransformBoundArgumentValue argument.Value
                argument.Parameter.Ordinal, cache expression
            ) |> Map.ofSeq
        let arguments = operation.Property.Parameters |> Seq.map (fun p -> arguments[p.Ordinal]) |> List.ofSeq
        List.ofSeq bindings, target, arguments

    /// The System.Index or System.Range type
    member this.IndexOrRangeType (name: string) =
        env.SemanticModel.Compilation.GetTypeByMetadataName("System." + name)

    /// `new Index(value, fromEnd)`
    member this.NewIndex (value: Expression, fromEnd: bool) =
        let t = this.IndexOrRangeType "Index"
        let ctor = t.InstanceConstructors |> Seq.find (fun c -> c.Parameters.Length = 2)
        Ctor(sr.ReadNamedType t, sr.ReadConstructor ctor, [ value; Value (Bool fromEnd) ])

    /// The offset of a System.Index value in a collection of the given length.
    /// `^n` gives `length - n` directly.
    member this.IndexOffset (index: ExpressionSyntax, length: Expression) =
        let rec skipParens (e: ExpressionSyntax) =
            match e with
            | :? ParenthesizedExpressionSyntax as p -> skipParens p.Expression
            | _ -> e
        match skipParens index with
        | :? PrefixUnaryExpressionSyntax as p when p.Kind() = SyntaxKind.IndexExpression ->
            length ^- this.TransformExpression (ExpressionData.FromNode p.Operand)
        | _ ->
            let getOffset = this.IndexOrRangeType("Index").GetMembers("GetOffset") |> Seq.exactlyOne :?> IMethodSymbol
            call getOffset (Some (this.TransformExpression (ExpressionData.FromNode index))) [ length ]

    /// `s[^1]`, `s[1..^1]` on a type with an int indexer (or `Slice`/`Substring`) and a `Length` or `Count`
    member this.TransformImplicitIndexer (op: IImplicitIndexerReferenceOperation, instance: Expression, argument: ExpressionSyntax) =
        let inst = Id.New("$i", mut = false)
        let length =
            match op.LengthSymbol with
            | :? IPropertySymbol as p -> call (getMethodOf p) (Some (Var inst)) []
            | s -> failwithf "Unexpected length symbol for implicit indexer: %O" s
        let body =
            match op.IndexerSymbol with
            | :? IPropertySymbol as p ->
                call (getMethodOf p) (Some (Var inst)) [ this.IndexOffset(argument, length) ]
            | :? IMethodSymbol as m ->
                let getOffsetAndLength = this.IndexOrRangeType("Range").GetMembers("GetOffsetAndLength") |> Seq.exactlyOne :?> IMethodSymbol
                let range = this.TransformExpression (ExpressionData.FromNode argument)
                let ol = Id.New("$r", mut = false)
                Let (ol, call getOffsetAndLength (Some range) [ length ],
                    call m (Some (Var inst)) [ ItemGet(Var ol, Value (Int 0), Pure); ItemGet(Var ol, Value (Int 1), Pure) ])
            | s -> failwithf "Unexpected indexer symbol for implicit indexer: %O" s
        Let (inst, instance, body)

    member this.TransformElementAccess (node: ExpressionSyntax, expr, args: BracketedArgumentListData) =
        // TODO : static indexer?
        let expression =
            match expr with
            | Some e -> this.TransformExpression e
            | None ->
                match env.Initializing with
                | Some i -> Var i
                | None -> Var env.Conditional.Value
        let symbol =
            match env.SemanticModel.GetSymbolInfo(node).Symbol with
            | :? IPropertySymbol as p -> p
            | _ -> null
        let isSystemType name (t: ITypeSymbol) =
            not (isNull t) && t.Name = name && not (isNull t.ContainingNamespace) && t.ContainingNamespace.ToDisplayString() = "System"
        let singleArgument () =
            match List.ofSeq args.Node.Arguments with
            | [ a ] -> Some a.Expression
            | _ -> None
        let singleArgumentOf name =
            singleArgument () |> Option.filter (fun a -> env.SemanticModel.GetTypeInfo(a).Type |> isSystemType name)
        match env.SemanticModel.GetOperation(node) with
        | :? IImplicitIndexerReferenceOperation as op ->
            this.TransformImplicitIndexer(op, expression, (singleArgument ()).Value)
        | _ ->
        match (if symbol = null then singleArgumentOf "Index" else None) with
        | Some index ->
            // array[^1]: the array expression is evaluated once, without a Let so that it stays assignable
            let target, array =
                match IgnoreExprSourcePos expression with
                | Var _ | Value _ | FieldGet (Some (Var _), _, _) -> expression, expression
                | _ ->
                    let a = Id.New("$a")
                    Sequential [ NewVar (a, expression); Var a ], Var a
            ItemGet(target, this.IndexOffset(index, ItemGet(array, Value (String "length"), NoSideEffect)), NoSideEffect)
        | None ->
        match (if symbol = null then singleArgumentOf "Range" else None) with
        | Some range ->
            // array[1..^1]
            let runtimeHelpers = env.SemanticModel.Compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.RuntimeHelpers")
            let getSubArray = runtimeHelpers.GetMembers("GetSubArray") |> Seq.exactlyOne :?> IMethodSymbol
            let elemType = (env.SemanticModel.GetTypeInfo(node).Type :?> IArrayTypeSymbol).ElementType
            call (getSubArray.Construct(elemType)) None [ expression; this.TransformExpression (ExpressionData.FromNode range) ]
        | None ->
        if symbol = null then
            let argumentList = args |> this.TransformBracketedArgumentList
            // TODO: make setter possible for 2-dim arrays
            List.fold (fun e a -> ItemGet(e, a, NoSideEffect)) expression argumentList
        else
            let bindings, target, arguments = this.ReadIndexerTarget(node, expression)
            call (getMethodOf symbol) (Some target) arguments
            |> List.foldBack (fun (v, e) body -> Let(v, e, body)) bindings

    member this.TransformElementAccessExpression (x: ElementAccessExpressionData) : _ =
        this.TransformElementAccess(x.Node, Some x.Expression, x.ArgumentList)

    member this.TransformImplicitElementAccess (x: ImplicitElementAccessData) : _ =
        this.TransformElementAccess(x.Node, None, x.ArgumentList)

    member this.TransformArgument (x: ArgumentData) : option<int> * Expression =
        let namedParamOrdinal = 
            x.NameColon |> Option.bind (fun nc ->
                match env.SemanticModel.GetSymbolInfo(nc.Name.Node).Symbol with
                | :? IParameterSymbol as symbol -> Some symbol.Ordinal
                | _ -> None
            )
        let expression = x.Expression |> this.TransformExpression
        let value =
            match x.RefKindKeyword with
            | Some ArgumentRefKindKeyword.RefKeyword 
            | Some ArgumentRefKindKeyword.OutKeyword
            | Some ArgumentRefKindKeyword.InKeyword ->
                createRef expression
            | None when
                (match env.SemanticModel.GetOperation(x.Node) with
                 | :? IArgumentOperation as a when not (isNull a.Parameter) ->
                    a.Parameter.RefKind = RefKind.In || a.Parameter.RefKind = RefKind.RefReadOnlyParameter
                 | _ -> false) ->
                // the `in` keyword can be left out, the callee still reads a reference
                match IgnoreExprSourcePos expression with
                | Var _ | ItemGet _ | FieldGet _ -> createRef expression
                | _ ->
                    let v = Id.New(mut = true)
                    Let(v, expression, createRef (Var v))
            | None ->
                this.CopyIfMutableStruct x.Expression.Node expression
        namedParamOrdinal, value

    member this.TransformArgumentList (x: ArgumentListData) =
        x.Arguments |> Seq.map this.TransformArgument |> List.ofSeq |> fixNonTrailingNamedArguments

    member this.TransformBracketedArgumentList (x: BracketedArgumentListData) =
        x.Arguments |> Seq.map this.TransformArgument |> Seq.map snd |> List.ofSeq
 
    member this.TransformLiteralExpression (x: LiteralExpressionData) =
        match env.SemanticModel.GetTypeInfo(x.Node).Type with
        | :? INamedTypeSymbol as t when
                x.Node.IsKind SyntaxKind.DefaultLiteralExpression && t.IsValueType
                && not (env.SemanticModel.GetConstantValue(x.Node).HasValue) ->
            DefaultValueOf (sr.ReadType t)
        | _ -> getConstantValueOfExpression x.Node

    member this.TransformStatement (x: StatementData) : Statement =
        try
            match x with
            | StatementData.CommonForEachStatement    x -> this.TransformCommonForEachStatement x
            | StatementData.Block                     x -> this.TransformBlock x
            | StatementData.LocalFunctionStatement    x -> this.TransformLocalFunctionStatement x
            | StatementData.LocalDeclarationStatement x -> this.TransformLocalDeclarationStatement x
            | StatementData.ExpressionStatement       x -> this.TransformExpressionStatement x
            | StatementData.EmptyStatement            x -> this.TransformEmptyStatement x
            | StatementData.LabeledStatement          x -> this.TransformLabeledStatement x
            | StatementData.GotoStatement             x -> this.TransformGotoStatement x
            | StatementData.BreakStatement            x -> this.TransformBreakStatement x
            | StatementData.ContinueStatement         x -> this.TransformContinueStatement x
            | StatementData.ReturnStatement           x -> this.TransformReturnStatement x
            | StatementData.ThrowStatement            x -> this.TransformThrowStatement x
            | StatementData.YieldStatement            x -> this.TransformYieldStatement x
            | StatementData.WhileStatement            x -> this.TransformWhileStatement x
            | StatementData.DoStatement               x -> this.TransformDoStatement x
            | StatementData.ForStatement              x -> this.TransformForStatement x
            | StatementData.UsingStatement            x -> this.TransformUsingStatement x
            | StatementData.FixedStatement            _ -> NotSupported "fixed"
            | StatementData.CheckedStatement          x -> this.TransformCheckedStatement x
            | StatementData.UnsafeStatement           _ -> NotSupported "unsafe"
            | StatementData.LockStatement             _ -> NotSupported "lock"
            | StatementData.IfStatement               x -> this.TransformIfStatement x
            | StatementData.SwitchStatement           x -> this.TransformSwitchStatement x
            | StatementData.TryStatement              x -> this.TransformTryStatement x             
        with e ->
            env.Compilation.AddError(Some (getSourcePos x.Node), WebSharper.Compiler.SourceError("Error while reading C# code: " + e.Message + " at " + e.StackTrace))
            ExprStatement (errorPlaceholderWith ("Error while reading C# code: " + e.Message))

    member this.TransformBlock (x: BlockData) : Statement =
        x.Statements |> List.ofSeq |> this.TransformStatementsWithUsings |> Block
        |> withStatementSourcePos x.Node  

    /// Statements of a block: a using declaration (`using var x = ...;`) disposes its variables when the rest
    /// of the block exits, in reverse order, skipping null values
    member this.TransformStatementsWithUsings (statements: StatementData list) : Statement list =
        match statements with
        | [] -> []
        | StatementData.LocalDeclarationStatement d :: rest when d.Node.UsingKeyword.Kind() <> SyntaxKind.None ->
            let decls = d.Declaration |> this.TransformVariableDeclaration
            let isAsync = d.Node.AwaitKeyword.Kind() <> SyntaxKind.None
            let restStatements = this.TransformStatementsWithUsings rest
            let dispose (v: Id) =
                let call =
                    if isAsync then
                        Await (Call(Some (Var v), NonGeneric Definitions.IAsyncDisposable, NonGeneric Definitions.IAsyncDisposableDisposeAsync, []))
                    else
                        Call(Some (Var v), NonGeneric Definitions.IDisposable, NonGeneric Definitions.IDisposableDispose, [])
                If(Var v ^!= Value Null, ExprStatement call, Empty)
            [
                for ve in decls -> VarDeclaration ve |> withStatementSourcePos d.Node
                yield TryFinally(Block restStatements, Block [ for v, _ in List.rev decls -> dispose v ])
            ]
        | s :: rest -> this.TransformStatement s :: this.TransformStatementsWithUsings rest

    member this.TransformEmptyStatement (x: EmptyStatementData) : Statement =
        Empty

    member this.TransformLabeledStatement (x: LabeledStatementData) : Statement =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let label = env.GetLabelId(symbol)
        let statement = x.Statement |> this.TransformStatement
        if not (env.JumpLabels.ContainsKey symbol) then Labeled (label, statement) else
        let breakLabel, continueLabel = env.GetJumpLabels symbol
        let continueAtEnd body = Block [ body; Labeled(continueLabel, Empty) ]
        // for and foreach introduce declarations and disposal around the actual loop.
        let rec addContinueTarget statement =
            match statement with
            | StatementSourcePos(pos, s) -> StatementSourcePos(pos, addContinueTarget s)
            | For(init, cond, incr, body) -> For(init, cond, incr, continueAtEnd body)
            | While(cond, body) -> While(cond, continueAtEnd body)
            | DoWhile(body, cond) -> DoWhile(continueAtEnd body, cond)
            | ForOf(v, e, body, isAwait) -> ForOf(v, e, continueAtEnd body, isAwait)
            | Block statements ->
                match List.rev statements with
                | last :: rest -> Block(List.rev rest @ [ addContinueTarget last ])
                | [] -> statement
            | TryFinally(body, final) -> TryFinally(addContinueTarget body, final)
            | _ -> statement
        Block [ Labeled(label, addContinueTarget statement); Labeled(breakLabel, Empty) ]
        |> withStatementSourcePos x.Node

    member this.TransformEqualsValueClause (x: EqualsValueClauseData) : Expression =
        x.Value |> this.TransformExpression |> this.CopyIfMutableStruct x.Value.Node

    member this.TransformNameColon (x: NameColonData) : Expression =
        x.Name |> this.TransformIdentifierName

    member this.TransformNameEquals (x: NameEqualsData) : Expression =
        x.Name |> this.TransformIdentifierName

    member this.TransformVariableDeclaration (x: VariableDeclarationData) : list<Id * Expression> =
        x.Variables |> Seq.map (this.TransformVariableDeclarator) |> List.ofSeq

    member this.TransformLocalFunctionStatement (x: LocalFunctionStatementData) : _ =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let parameterList = sr.ReadParameters symbol
        for p in parameterList do
            env.Parameters.Add(p.Symbol, (p.ParameterId, p.RefOrOut))
        let body = x.Body |> Option.map this.TransformBlock
        let expressionBody = x.ExpressionBody |> Option.map this.TransformArrowExpressionClause
        let id = env.GetLocalFunctionId(symbol)
 
        let b =
            match expressionBody with
            | Some b -> Return b
            | _ -> body.Value
        let b = this.WithTupleParameterCopies(symbol.Parameters, b)
        // an omitted argument is undefined: set the default value of the parameter
        let defaults =
            parameterList |> List.choose (fun p ->
                p.DefaultValue |> Option.map (fun v ->
                    VarSetStatement(p.ParameterId, Conditional(Var p.ParameterId ^=== Undefined, v, Var p.ParameterId))
                )
            )
        let b = if List.isEmpty defaults then b else CombineStatements (defaults @ [ b ])
        let b = this.FunctionBody(symbol, b)
 
        // TODO : generics?
        // the type parameters of a generic local function, numbered after the enclosing ones
        let generics =
            let outer = outerTypeParameterCount symbol
            symbol.TypeParameters |> Seq.map (fun t -> TSType.Param (outer + t.Ordinal)) |> List.ofSeq
        funcFromLambda(id, None, true, parameterList |> List.map (fun p -> p.ParameterId), b, generics)
        |> withStatementSourcePos x.Node

    member this.TransformLocalDeclarationStatement (x: LocalDeclarationStatementData) : Statement =
        x.Declaration |> this.TransformVariableDeclaration |> List.map VarDeclaration |> Block 
        |> withStatementSourcePos x.Node

    member this.TransformSingleVariableDesignation (x: SingleVariableDesignationData) : _ =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let id = 
            match symbol with
            | :? ILocalSymbol as s ->
                let id = Id.New(s.Name, not s.IsConst)
                env.Vars.Add(s, id)
                id
            | _ -> failwithf "this.TransformSingleVariableDesignation: invalid symbol type %A" symbol
        NewVar(id, Undefined)
        |> withExprSourcePos x.Node

    member this.TransformDiscardDesignation (x: DiscardDesignationData) : _ =
        Undefined

    member this.TransformParenthesizedVariableDesignation (x: ParenthesizedVariableDesignationData) : _ =
        let variables = x.Variables |> Seq.map this.TransformVariableDesignation |> List.ofSeq
        NewArray variables
        |> withExprSourcePos x.Node

    member this.TransformVariableDesignation (x: VariableDesignationData) : _ =
        match x with
        | VariableDesignationData.SingleVariableDesignation        x -> this.TransformSingleVariableDesignation x
        | VariableDesignationData.DiscardDesignation               x -> this.TransformDiscardDesignation x
        | VariableDesignationData.ParenthesizedVariableDesignation x -> this.TransformParenthesizedVariableDesignation x

    /// The method that deconstructs a value: known by Roslyn, looked up by the number of values otherwise
    member this.GetDeconstructMethod (typ: ITypeSymbol, info: Deconstruction option, count) =
        match info with
        | Some i when not (isNull i.Method) -> i.Method
        | _ ->
            let types = typ |> Seq.unfold (fun (t: ITypeSymbol) -> if isNull t then None else Some (t, t.BaseType :> ITypeSymbol))
            Seq.append types (Seq.cast<ITypeSymbol> typ.AllInterfaces)
            |> Seq.collect (fun t -> t.GetMembers("Deconstruct"))
            |> Seq.tryPick (function
                | :? IMethodSymbol as m when m.Parameters.Length = count && not m.IsStatic -> Some m
                | _ -> None
            )
            |> Option.defaultWith (fun () -> failwithf "Failed to find the Deconstruct method of %O" typ)

    member this.PatternSet (e, value, rTypOpt: ITypeSymbol option, ?info: Deconstruction) =
        let v = Id.New ("$m", mut = false)
        let rec trDesignation v (typ: ITypeSymbol option) (info: Deconstruction option) e =
            match IgnoreExprSourcePos e with
            | Var x ->
                VarSet(x, v) 
            | NewVar(nv, _) ->
                NewVar(nv, v) 
            | NewArray ds ->
                let nestedInfo i = info |> Option.bind (fun d -> d.Nested i)
                let items (types: ITypeSymbol list option) =
                    let tvalue = Id.New ("$m", mut = false)                
                    Let (tvalue, v,
                        Sequential(
                            ds |> List.mapi (fun i di -> 
                                let t = types |> Option.bind (List.tryItem i)
                                trDesignation (ItemGet(Var tvalue, Value (Int i), Pure)) t (nestedInfo i) di      
                            )
                        )
                    )
                match typ with
                | None -> items None // parenthesized variable designation
                | Some (:? INamedTypeSymbol as t) when t.IsTupleType ->
                    items (t.TupleElements |> Seq.map (fun f -> f.Type) |> List.ofSeq |> Some)
                | Some (:? INamedTypeSymbol as t) when (sr.ReadNamedType t).Entity.Value.FullName.StartsWith "System.Tuple" ->
                    // the last type argument of a long tuple is another tuple
                    items (t.TypeArguments |> Seq.truncate 7 |> List.ofSeq |> Some)
                | Some t ->
                    let m = this.GetDeconstructMethod(t, info, ds.Length)
                    let isExtension = m.IsStatic
                    let types = m.Parameters |> Seq.skip (if isExtension then 1 else 0) |> Seq.map (fun p -> p.Type) |> List.ofSeq
                    let vars = types |> List.map (fun t -> Id.New(mut = false, typ = sr.ReadType t))
                    let refs = vars |> List.map (fun i -> MakeRef (Var i) (fun e -> VarSet(i, e)) i.VarType)
                    Sequential [
                        for v in vars do yield NewVar(v, Undefined)
                        if isExtension then yield call m None (v :: refs)
                        else yield call m (Some v) refs
                        for i, (di, (v, t)) in Seq.indexed (Seq.zip ds (Seq.zip vars types)) do
                            yield trDesignation (Var v) (Some t) (nestedInfo i) di
                    ]
            | Undefined -> Undefined
            | FieldGet(o, td, f) ->
                FieldSet(o, td, f, v)
            | ItemGet(o, i, _) ->
                ItemSet(o, i, v)
            | Call(t, td, g, []) ->
                Call(t, td, setterOf g, [ v ])
            | _ -> failwithf "Unexpected form in variable designation: %s" (Debug.PrintExpression e)
            |> WithSourcePosOfExpr e
        Let(v, value, trDesignation (Var v) rTypOpt info e)

    member this.TransformDeclarationExpression (x: DeclarationExpressionData) : _ =
        x.Designation |> this.TransformVariableDesignation

    member this.TransformExpressionStatement (x: ExpressionStatementData) : Statement =
        x.Expression |> this.TransformExpression |> ExprStatement

    member this.TransformVariableDeclarator (x: VariableDeclaratorData) : Id * Expression =    
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let id, ftyp = 
            match symbol with
            | :? ILocalSymbol as s ->
                let id = trLocalId s
                env.Vars.Add(s, id)
                id, None
            | :? IFieldSymbol as s ->
                Id.New(s.Name), Some s.Type
            | _ -> failwithf "this.TransformVariableDeclarator: invalid symbol type %A" symbol
        let initializer =
            match x.Initializer with
            | Some i -> i |> this.TransformEqualsValueClause |> fun e -> this.CopyIntoMutatedTuple(symbol, i.Value.Node, e)
            | _ ->  
            match ftyp with
            // a field of a type parameter type has no known default without the type argument: null, it is
            // usually set by a constructor (`default(T)` in code still needs [Inline])
            | Some t when t.TypeKind = TypeKind.TypeParameter -> Value Null
            | Some t -> DefaultValueOf (sr.ReadType t)
            | _ ->
            match symbol with
            | :? ILocalSymbol as s when isMutableStruct s.Type || s.Type.IsTupleType ->
                // fields of a struct or tuple local can be assigned before the whole value
                DefaultValueOf (sr.ReadType s.Type)
            | _ -> Undefined
        id, initializer

    member this.TransformSwitchStatement (x: SwitchStatementData) : Statement =
        let expression = x.Expression |> this.TransformExpression
        let sections = x.Sections |> Seq.map (this.TransformSwitchSection) |> List.ofSeq
        let hasPattern = 
            sections |> List.exists (fst >> List.exists (function PatternLabel _ -> true | _ -> false))
        if hasPattern then
            let sv = Id.New("$sv", mut = false)
            let defaultSection, nonDefaultSections =
                sections |> List.partition (fst >> List.exists (function DefaultLabel -> true | _ -> false)) 
            
            let defaultBody =
                match defaultSection with
                | [] -> Empty
                | (_, s) :: _ -> removeBreaksTr.TransformStatement s

            Let (sv, expression, 
                let nestedIfs =
                    (nonDefaultSections, defaultBody) 
                    ||> List.foldBack (fun (labels, body) rest ->
                        let condition =
                            labels |> List.map (function
                                | DefaultLabel -> failwith "impossible"
                                | ConstantLabel c -> Var sv ^== c
                                | PatternLabel p -> p sv
                            )
                            |> List.reduce (^||)
                        If (condition, removeBreaksTr.TransformStatement body, rest)
                    )
                StatementExpr(nestedIfs, None)
            )
            |> ExprStatement
        else
            let sections = 
                sections |> List.map (fun (labels, body) ->
                    labels |> List.map (function
                        | DefaultLabel -> None
                        | ConstantLabel c -> Some c
                        | PatternLabel _ -> failwith "impossible"
                    ), body
                )

            CSharpSwitch (expression, sections)
            |> withStatementSourcePos x.Node

    member this.TransformSwitchSection (x: SwitchSectionData) : list<CSharpSwitchLabel> * Statement =
        let labels = x.Labels |> Seq.map (this.TransformSwitchLabel) |> List.ofSeq
        let statements = x.Statements |> Seq.map (this.TransformStatement) |> List.ofSeq |> CombineStatements
        labels, statements

    member this.TransformSwitchLabel (x: SwitchLabelData) : CSharpSwitchLabel =
        match x with
        | SwitchLabelData.CasePatternSwitchLabel x -> this.TransformCasePatternSwitchLabel x
        | SwitchLabelData.CaseSwitchLabel        x -> this.TransformCaseSwitchLabel x
        | SwitchLabelData.DefaultSwitchLabel     x -> DefaultLabel

    member this.TransformWhenClause (x: WhenClauseData) : _ =
        x.Condition |> this.TransformExpression

    member this.TransformCasePatternSwitchLabel (x: CasePatternSwitchLabelData) : CSharpSwitchLabel =
        let pattern = x.Pattern |> this.TransformPattern
        let whenClause = x.WhenClause |> Option.map this.TransformWhenClause
        match whenClause with
        | None -> PatternLabel pattern
        | Some w -> PatternLabel (fun i -> pattern i ^&& w)

    member this.TransformCaseSwitchLabel (x: CaseSwitchLabelData) : CSharpSwitchLabel =
        match decimalConstantOpt x.Value.Node with
        | Some c -> PatternLabel (fun v -> Macros.UncheckedEquals (Var v) c)
        | None ->
        x.Value |> this.TransformExpression
        |> withExprSourcePos x.Node
        |> ConstantLabel

    member this.TransformGotoStatement (x: GotoStatementData) : Statement =
        match x.Kind with
        | GotoStatementKind.GotoStatement -> 
            let expr = x.Expression.Value.Node :?> IdentifierNameSyntax
            let symbol = env.SemanticModel.GetSymbolInfo(expr).Symbol :?> ILabelSymbol
            let label = env.GetLabelId(symbol)
            Goto label
        | GotoStatementKind.GotoCaseStatement ->
            let expression = x.Expression |> Option.map (this.TransformExpression)
            GotoCase expression
        | GotoStatementKind.GotoDefaultStatement -> 
            GotoCase None
        |> withStatementSourcePos x.Node

    member this.TransformBreakStatement (x: BreakStatementData) : Statement  =
        match x.Name with
        | Some name ->
            let symbol = env.SemanticModel.GetSymbolInfo(name.Node).Symbol :?> ILabelSymbol
            Goto (env.GetJumpLabels symbol |> fst)
        | None -> Break None
        |> withStatementSourcePos x.Node

    member this.TransformIfStatement (x: IfStatementData) =
        let condition = x.Condition |> this.TransformExpression
        match condition with
        | IsClientCall b ->
            if b then
                x.Statement |> this.TransformStatement
            else
                match x.Else with
                | Some e -> e |> this.TransformElseClause
                | _ -> Empty
        | _ ->
            let statement = x.Statement |> this.TransformStatement
            let else_ = 
                match x.Else with
                | Some e -> e |> this.TransformElseClause
                | _ -> Empty
            If (condition, statement, else_)
            |> withStatementSourcePos x.Node

    member this.TransformElseClause (x: ElseClauseData) : Statement =
        x.Statement |> this.TransformStatement

    member this.TransformAssignmentExpression (x: AssignmentExpressionData) : Expression =
        let withResultValue right makeExpr =
            let isValueNeeded = not (x.Node.Parent :? ExpressionStatementSyntax)
            if isValueNeeded then
                let rv = Id.New () // right side value stored for chaining
                Sequential [ makeExpr (NewVar (rv, right)); Var rv ]
            else
                makeExpr right   
        let isNullableDecimalOp = isNullableDecimal (env.SemanticModel.GetTypeInfo(x.Left.Node).Type)
        let opCall opTyp operator l r =
            if isNullableDecimalOp then
                liftDecimalOperator BinaryExpressionKind.AddExpression l r (fun l r -> Call(None, opTyp, operator, [l; r]))
            else
                Call(None, opTyp, operator, [l; r])
        let leftSymbol = env.SemanticModel.GetSymbolInfo(x.Left.Node).Symbol
        let trR =
            if Option.isSome env.Initializing then 
                RoslynTransformer(env.WithNotInitializing())
            else this
        match x.Right with
        | ExpressionData.InitializerExpression init when Option.isSome env.Initializing ->
            // nested member initializer `P = { ... }` initializes the current value of P
            let m = Id.New("$m", mut = false)
            Let (m, this.TransformExpression x.Left, RoslynTransformer(env.WithInitializing(m)).TransformInitializerExpression init)
        | _ ->
        match leftSymbol with
        | :? IPropertySymbol as leftSymbol ->
            if leftSymbol.IsIndexer then
                let expression =
                    match x.Left.Node with
                    | :? ElementAccessExpressionSyntax as element ->
                        this.TransformExpression (ExpressionData.FromNode element.Expression)
                    | _ ->
                        match env.Initializing with
                        | Some i -> Var i
                        | None -> Var env.Conditional.Value
                let bindings, target, arguments = this.ReadIndexerTarget(x.Left.Node, expression)
                let set value = call (setMethodOf leftSymbol) (Some target) (arguments @ [ value ])
                let right = x.Right |> trR.TransformExpression |> this.CopyIfMutableStruct x.Right.Node
                let result =
                    match x.Kind with
                    | AssignmentExpressionKind.SimpleAssignmentExpression -> withResultValue right set
                    | AssignmentExpressionKind.CoalesceAssignmentExpression ->
                        let old = Id.New(mut = false)
                        Let(old, call (getMethodOf leftSymbol) (Some target) arguments,
                            Conditional(Var old ^== Value Null, withResultValue right set, Var old))
                    | _ ->
                        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
                        let opTyp, operator = getTypeAndMethod symbol
                        let left = call (getMethodOf leftSymbol) (Some target) arguments
                        withResultValue (opCall opTyp operator left right) set
                List.foldBack (fun (v, e) body -> Let(v, e, body)) bindings result
            elif isNull (setMethodOf leftSymbol) then
                // init property
                let td = leftSymbol.ContainingType |> sr.ReadNamedTypeDefinition
                let right = x.Right |> trR.TransformExpression |> this.CopyIfMutableStruct x.Right.Node
                if leftSymbol.IsStatic then
                    withResultValue right <| fun rv -> FieldSet(None, NonGeneric td, leftSymbol.Name, rv)
                else
                    withResultValue right <| fun rv -> FieldSet(Some (Var env.This.Value), NonGeneric td, leftSymbol.Name, rv)
            else
                let typ, setter = getTypeAndMethod (setMethodOf leftSymbol)
                //if leftSymbol.IsIndexer // TODO property indexers
                match x.Kind with
                | AssignmentExpressionKind.SimpleAssignmentExpression ->
                    let right = x.Right |> trR.TransformExpression |> this.CopyIfMutableStruct x.Right.Node
                    if leftSymbol.IsStatic then
                        withResultValue right <| fun rv -> Call(None, typ, setter, [rv])
                    else
                        let left = x.Left |> this.TransformExpression
                        // eliminate getter
                        match IgnoreExprSourcePos left with
                        | Call (thisOpt, _, _, args) ->
                            withResultValue right <| fun rv -> Call (thisOpt, typ, setter, args @ [rv])
                        | _ -> failwithf "this.TransformAssignmentExpression: getter expression not recognized for creating assigment"
                | AssignmentExpressionKind.CoalesceAssignmentExpression ->
                    let left = x.Left |> this.TransformExpression
                    let right = x.Right |> trR.TransformExpression |> this.CopyIfMutableStruct x.Right.Node
                    let coalesced = Binary(left, BinaryOperator.``??``, right)
                    if leftSymbol.IsStatic then
                        withResultValue coalesced <| fun rv -> Call(None, typ, setter, [rv])
                    else
                        // eliminate getter
                        match IgnoreExprSourcePos left with
                        | Call (thisOpt, _, _, args) ->
                            withResultValue coalesced <| fun rv -> Call (thisOpt, typ, setter, args @ [rv])
                        | _ -> failwithf "this.TransformAssignmentExpression: getter expression not recognized for creating assigment"
                | _ ->
                    let left = x.Left |> this.TransformExpression
                    let right = x.Right |> trR.TransformExpression |> this.CopyIfMutableStruct x.Right.Node
                    let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
                    let opTyp, operator = getTypeAndMethod symbol
                    if leftSymbol.IsStatic then
                        withResultValue (opCall opTyp operator left right) <| fun rv -> 
                            Call(None, typ, setter, [rv]) 
                    else
                        let left = x.Left |> this.TransformExpression
                        // eliminate getter
                        match IgnoreExprSourcePos left with
                        | Call (thisOpt, getterType, getter, args) ->
                            let bindings = ResizeArray<Id * Expression>()
                            let cache expression =
                                let id = Id.New(mut = false)
                                bindings.Add(id, expression)
                                Var id
                            let target = thisOpt |> Option.map cache
                            let args = args |> List.map cache
                            let leftWithTemps = Call(target, getterType, getter, args)
                            let result =
                                withResultValue (opCall opTyp operator leftWithTemps right) <| fun rv ->
                                    Call(target, typ, setter, args @ [rv])
                            List.foldBack (fun (v, e) body -> Let(v, e, body)) (List.ofSeq bindings) result
                        | _ -> failwith "this.TransformAssignmentExpression: getter expression not recognized for creating compound assigment"
        | _ ->
        let left = x.Left |> this.TransformExpression
        let right = x.Right |> trR.TransformExpression |> this.CopyIfMutableStruct x.Right.Node
        let right =
            if x.Kind = AssignmentExpressionKind.SimpleAssignmentExpression then
                this.CopyIntoMutatedTuple(leftSymbol, x.Right.Node, right)
            else right
        match x.Kind with
        | AssignmentExpressionKind.SimpleAssignmentExpression ->
            match IgnoreExprSourcePos left with
            | Var id -> VarSet(id, right)
            | FieldGet (obj, ty, f) -> FieldSet (obj, ty, f, right)
            | ItemGet(obj, i, _) -> ItemSet (obj, i, right)
            | Application(ItemGet (r, Value (String "get"), _), [], _) ->
                // when right is also a ref, this is a ref local set
                match r, right with
                | Var id, Object [ 
                    "get", MemberKind.Simple, (Function ([], None, _, Return getVal)); 
                    "set", MemberKind.Simple, (Function ([_], None, _, ExprStatement _)) ] ->
                        VarSet(id, right)
                | _ ->
                    withResultValue right <| SetRef r
            | Call (thisOpt, typ, getter, args) ->
                withResultValue right <| fun rv -> Call (thisOpt, typ, setterOf getter, args @ [rv])
            | e -> 
                let rTyp =
                    let info = env.SemanticModel.GetTypeInfo(x.Right.Node)
                    // `(null, 1)` has no type of its own
                    if isNull info.Type then info.ConvertedType else info.Type
                this.PatternSet(e, right, Option.ofObj rTyp, Deconstruction.OfInfo(env.SemanticModel.GetDeconstructionInfo(x.Node)))
        | AssignmentExpressionKind.CoalesceAssignmentExpression ->
            let op = MutatingBinaryOperator.``??=``
            match IgnoreExprSourcePos left with
            | Var _
            | FieldGet _
            | ItemGet _ -> MutatingBinary(left, op, right)
            | Application(ItemGet (r, Value (String "get"), _), [], _) ->
                // when right is also a ref, this is a ref local set
                let coalesced = Binary(left, BinaryOperator.``??``, right)
                match r, right with
                | Var id, Object [ 
                    "get", MemberKind.Simple, (Function ([], None, _, Return getVal)); 
                    "set", MemberKind.Simple, (Function ([_], None, _, ExprStatement _)) ] ->
                        VarSet(id, coalesced)
                | _ ->
                    withResultValue coalesced <| SetRef r
            | Call (thisOpt, typ, getter, args) ->
                let coalesced = Binary(left, BinaryOperator.``??``, right)
                withResultValue coalesced <| fun rv -> Call (thisOpt, typ, setterOf getter, args @ [rv])
            | e -> failwithf "AssignmentExpression left side not handled: %s" (Debug.PrintExpression e)
        | _ ->
            let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
            let opTyp, operator = getTypeAndMethod symbol
            let leftT = env.SemanticModel.GetTypeInfo(x.Left.Node).Type
            let leftTyp = leftT |> sr.ReadType
            let e = IgnoreExprSourcePos left
            // integral + - * / % << need truncating, wrapping or a zero check, not JavaScript's += etc.
            let isIntegralArith =
                not (isNull leftT) &&
                (match leftT.SpecialType with
                 | SpecialType.System_SByte | SpecialType.System_Byte | SpecialType.System_Int16 | SpecialType.System_UInt16
                 | SpecialType.System_Int32 | SpecialType.System_UInt32 | SpecialType.System_Int64 | SpecialType.System_UInt64 -> true
                 | _ -> false) &&
                (match x.Kind with
                 | AssignmentExpressionKind.AddAssignmentExpression | AssignmentExpressionKind.SubtractAssignmentExpression
                 | AssignmentExpressionKind.MultiplyAssignmentExpression | AssignmentExpressionKind.DivideAssignmentExpression
                 | AssignmentExpressionKind.ModuloAssignmentExpression | AssignmentExpressionKind.LeftShiftAssignmentExpression -> true
                 | _ -> false)
            let direct = 
                if numericTypes.Contains opTyp.Entity.Value.FullName && not isIntegralArith then
                    match leftTyp with
                    | ConcreteType ft when numericTypes.Contains ft.Entity.Value.FullName ->
                        match e with
                        | Var _ 
                        | ItemGet _ 
                        | FieldGet _ ->
                            let op =
                                match x.Kind with
                                | AssignmentExpressionKind.SimpleAssignmentExpression
                                | AssignmentExpressionKind.CoalesceAssignmentExpression ->
                                    failwith "impossible"    
                                | AssignmentExpressionKind.AddAssignmentExpression ->
                                    MutatingBinaryOperator.``+=``
                                | AssignmentExpressionKind.SubtractAssignmentExpression ->  
                                    MutatingBinaryOperator.``-=``
                                | AssignmentExpressionKind.MultiplyAssignmentExpression ->   
                                    MutatingBinaryOperator.``*=``
                                | AssignmentExpressionKind.DivideAssignmentExpression ->    
                                    MutatingBinaryOperator.``/=``
                                | AssignmentExpressionKind.ModuloAssignmentExpression ->     
                                    MutatingBinaryOperator.``%=``
                                | AssignmentExpressionKind.AndAssignmentExpression ->        
                                    MutatingBinaryOperator.``&=``
                                | AssignmentExpressionKind.ExclusiveOrAssignmentExpression ->
                                    MutatingBinaryOperator.``^=``
                                | AssignmentExpressionKind.OrAssignmentExpression ->         
                                    MutatingBinaryOperator.``|=``
                                | AssignmentExpressionKind.LeftShiftAssignmentExpression ->  
                                    MutatingBinaryOperator.``<<=``
                                | AssignmentExpressionKind.RightShiftAssignmentExpression -> 
                                    MutatingBinaryOperator.``>>=``
                                | AssignmentExpressionKind.UnsignedRightShiftAssignmentExpression ->
                                    MutatingBinaryOperator.``>>>=``
                            MutatingBinary(left, op, right) |> Some
                        | _ -> None
                    | _ -> None
                else None
            match direct with
            | Some d -> d
            | _ ->
            let isEvent = leftSymbol :? IEventSymbol
            let opOverload =
                if not symbol.IsStatic && not isEvent then
                    if operator.Entity.Value.Parameters.Length = 1 then
                        // instance operator overload
                        Call (Some left, opTyp, operator, [right]) |> Some
                    elif not (isNull symbol.AssociatedExtensionImplementation) && operator.Entity.Value.Parameters.Length = 2 then
                        // extension operator overload
                        Call (None, opTyp, operator, [left; right]) |> Some
                    else
                        None
                else
                    None
            match opOverload with
            | Some o -> o
            | _ ->
            // numeric promotion (byte += int uses int's +) is not a user conversion: the result is narrowed below
            let implicitConv = not isEvent && not isIntegralArith && not isNullableDecimalOp && leftTyp <> operator.Entity.Value.Parameters.Head
            let convGet =
                if implicitConv then
                    let convTyp, convMeth = getImplicitConversionMethod leftT symbol.Parameters[0].Type
                    fun value -> Call(None, convTyp, convMeth, [value])
                else
                    id
            let convSet =
                if implicitConv then
                    let convTyp, convMeth = getImplicitConversionMethod symbol.ReturnType leftT
                    fun value -> Call(None, convTyp, convMeth, [value])
                elif isIntegralArith then
                    wrapIntegral leftT
                else
                    id
            match IgnoreExprSourcePos left with
            | Var id -> VarSet(id, opCall opTyp operator (left |> convGet) right |> convSet)
            | FieldGet (obj, ty, f) -> 
                if isEvent then
                    Call(obj, opTyp, operator, [right])
                else
                match obj with
                | None ->
                    FieldSet (None, ty, f, opCall opTyp operator (left |> convGet) right |> convSet)
                | Some obj ->
                    let m = Id.New ()
                    let leftWithM = FieldGet (Some (Var m), ty, f) |> convGet
                    Let (m, obj, FieldSet (Some (Var m), ty, f, opCall opTyp operator leftWithM right |> convSet)) 
            | ItemGet(obj, i, _) ->
                let m = Id.New ()
                let j = Id.New ()
                let leftWithM = ItemGet (Var m, Var j, NoSideEffect) |> convGet
                Let (m, obj, Let (j, i, ItemSet(Var m, Var j, opCall opTyp operator leftWithM right |> convSet)))
            | Application(ItemGet (r, Value (String "get"), _), [], _) ->
                withResultValue (opCall opTyp operator (left |> convGet) right |> convSet) <| SetRef r
            | Call (thisOpt, typ, getter, args) ->
                withResultValue (opCall opTyp operator (left |> convGet) right |> convSet) <| fun rv ->
                    Call (thisOpt, typ, setterOf getter, args @ [rv])
            | e -> failwithf "AssignmentExpression left side not handled: %s" (Debug.PrintExpression e)
            
        |> withExprSourcePos x.Node

    member this.TransformParenthesizedExpression (x: ParenthesizedExpressionData) : Expression =
        x.Expression |> this.TransformExpression

    member this.TransformTupleExpression (x: TupleExpressionData) : _ =
        let arguments = x.Arguments |> Seq.map this.TransformArgument |> List.ofSeq
        NewArray (arguments |> List.map snd)

    member this.TransformBinaryExpression (x: BinaryExpressionData) : Expression =
        let left = x.Left |> this.TransformExpression
        match x.Kind with
        | BinaryExpressionKind.IsExpression -> 
            let rightType = env.SemanticModel.GetTypeInfo(x.Right.Node).ConvertedType |> sr.ReadType
            TypeCheck (left, rightType)
        | BinaryExpressionKind.AsExpression -> 
            let rightType = env.SemanticModel.GetTypeInfo(x.Right.Node).ConvertedType |> sr.ReadType
            let asVar = Id.New ()
            Let (asVar, left, Conditional (TypeCheck (Var asVar, rightType), Var asVar, Value Null))
        | _ ->
        let right = x.Right |> this.TransformExpression
        match x.Kind with
        | BinaryExpressionKind.LogicalOrExpression ->
            Conditional(left, Value (Bool true), right)
        | BinaryExpressionKind.LogicalAndExpression ->
            Conditional(left, right, Value (Bool false))
        | BinaryExpressionKind.CoalesceExpression ->
            Binary(left, BinaryOperator.``??``, right)
        | BinaryExpressionKind.AddExpression when
            (let t = env.SemanticModel.GetTypeInfo(x.Node).Type in not (isNull t) && t.SpecialType = SpecialType.System_String) ->
            // string concatenation: the non-string operand is converted with its .NET ToString (bool "True", enum
            // names, double "1E+21", tuples); strings, chars and integers concatenate like in JavaScript
            let operand (e: Expression) (node: ExpressionSyntax) =
                let t = env.SemanticModel.GetTypeInfo(node).Type
                if isNull t then e else
                match t.SpecialType with
                | SpecialType.System_String | SpecialType.System_Char
                | SpecialType.System_SByte | SpecialType.System_Byte | SpecialType.System_Int16 | SpecialType.System_UInt16
                | SpecialType.System_Int32 | SpecialType.System_UInt32 | SpecialType.System_Int64 | SpecialType.System_UInt64 -> e
                | _ -> fst (this.InterpolationHoleToString(e, t))
            Binary(operand left x.Left.Node, BinaryOperator.``+``, operand right x.Right.Node)
        | _ -> 
            let leftTypeSymbol = env.SemanticModel.GetTypeInfo(x.Left.Node).Type
            let rightTypeSymbol = env.SemanticModel.GetTypeInfo(x.Right.Node).Type
            let tupleOp =
                if leftTypeSymbol.IsTupleType && rightTypeSymbol.IsTupleType then
                    match x.Kind with
                    | BinaryExpressionKind.EqualsExpression ->
                        Some (Macros.UncheckedEquals left right)   
                    | BinaryExpressionKind.NotEqualsExpression ->
                        Some (Unary(UnaryOperator.``!``, Macros.UncheckedEquals left right))                       
                    | _ -> None
                else None
            match tupleOp with
            | Some res -> res
            | _ ->
                let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
                // `==` on class instances without an operator of their own is reference equality in .NET
                // (boxed structs and delegates keep WebSharper's value equality: JavaScript doesn't box)
                let isClass (t: ITypeSymbol) =
                    not (isNull t) && t.TypeKind = TypeKind.Class && t.SpecialType = SpecialType.None
                let isNullLiteral (e: ExpressionSyntax) =
                    match e with
                    | :? LiteralExpressionSyntax as l -> l.Kind() = SyntaxKind.NullLiteralExpression || l.Kind() = SyntaxKind.DefaultLiteralExpression
                    | _ -> false
                let referenceEquality =
                    not (isNull symbol) && symbol.MethodKind = MethodKind.BuiltinOperator
                    && not (isNull symbol.ContainingType) && symbol.ContainingType.SpecialType = SpecialType.System_Object
                    && (isClass leftTypeSymbol || isClass rightTypeSymbol)
                    && not (isNullLiteral x.Left.Node || isNullLiteral x.Right.Node)
                match x.Kind with
                | BinaryExpressionKind.EqualsExpression when referenceEquality -> Binary(left, BinaryOperator.``===``, right)
                | BinaryExpressionKind.NotEqualsExpression when referenceEquality -> Binary(left, BinaryOperator.``!==``, right)
                | _ ->
                let typ, meth = getTypeAndMethod symbol
                if typ.Entity = Definitions.Decimal && (isNullableDecimal leftTypeSymbol || isNullableDecimal rightTypeSymbol) then
                    liftDecimalOperator x.Kind left right (fun l r -> Call(None, typ, meth, [l; r]))
                elif List.isEmpty meth.Generics then
                    // add fake generics type information to resolve nullable operations
                    let leftType = leftTypeSymbol |> sr.ReadType
                    let rightType = rightTypeSymbol |> sr.ReadType
                    let meth =
                        { meth with Generics = [leftType; rightType] }
                    Call(None, typ, meth, [left; right])
                else
                    Call(None, typ, meth, [left; right])
                |> fun e ->
                    let resT = env.SemanticModel.GetTypeInfo(x.Node).Type
                    let is32 = not (isNull resT) && (resT.SpecialType = SpecialType.System_Int32 || resT.SpecialType = SpecialType.System_UInt32)
                    // checked(...) operators (op_CheckedAddition, ...) throw instead of wrapping: keep their call
                    let isChecked = symbol.Name.StartsWith "op_Checked"
                    let arith op =
                        if isChecked then e
                        elif is32 then wrapIntegral resT (Binary(left, op, right))
                        else wrapIntegral resT e
                    match x.Kind with
                    // 32-bit + - * are plain JavaScript operators (what the numeric macro gives): building them here
                    // lets wrapIntegral use Math.imul for * and wrap a chain of + and - once
                    | BinaryExpressionKind.AddExpression when symbol.MethodKind = MethodKind.BuiltinOperator -> arith BinaryOperator.``+``
                    | BinaryExpressionKind.SubtractExpression when symbol.MethodKind = MethodKind.BuiltinOperator -> arith BinaryOperator.``-``
                    | BinaryExpressionKind.MultiplyExpression when symbol.MethodKind = MethodKind.BuiltinOperator -> arith BinaryOperator.``*``
                    | BinaryExpressionKind.LeftShiftExpression when symbol.MethodKind = MethodKind.BuiltinOperator ->
                        wrapIntegral resT e
                    | _ -> e
        |> withExprSourcePos x.Node

    member this.TransformConditionalExpression (x: ConditionalExpressionData) : Expression =
        let condition = x.Condition |> this.TransformExpression
        match condition with
        | IsClientCall b ->
            if b then x.WhenTrue |> this.TransformExpression
            else x.WhenFalse |> this.TransformExpression
        | _ ->
            let whenTrue = x.WhenTrue |> this.TransformExpression
            let whenFalse = x.WhenFalse |> this.TransformExpression
            Conditional(condition, whenTrue, whenFalse)
            |> withExprSourcePos x.Node

    member this.TransformMethodDeclarationBase (symbol: IMethodSymbol, parameterList, stBody, exprBody) : CSharpMethod =
        let returnType = sr.ReadType symbol.ReturnType
        for p in parameterList do
            env.Parameters.Add(p.Symbol, (p.ParameterId, p.RefOrOut))
        let body = 
            match stBody |> Option.map this.TransformBlock with
            | Some b -> b
            | _ -> 
            match exprBody |> Option.map this.TransformArrowExpressionClause with
            | Some v -> Block [ Return v ]
            | _ -> Empty

        {
            IsStatic = symbol.IsStatic
            Parameters = parameterList
            This = if symbol.IsStatic then None else env.This
            Body = this.WithTupleParameterCopies(symbol.Parameters, body)
            IsAsync = symbol.IsAsync
            ReturnType = returnType
        }

    member this.GetExtensionBlockParameter(symbol: IMethodSymbol, x: CSharpSyntaxNode, ?isArrow) =
        if symbol.IsStatic && not (defaultArg isArrow false) then
            None
        else
            match x.FirstAncestorOrSelf<ExtensionBlockDeclarationSyntax>() with
            | null -> 
                None
            | extNode ->
                let ext = extNode |> ExtensionBlockDeclarationData.FromNode
                ext.ParameterList |> Option.bind (this.TransformParameterList >> List.tryHead)

    member this.TransformMethodDeclaration (x: MethodDeclarationData) : CSharpMethod =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let extParam = this.GetExtensionBlockParameter(symbol, x.Node)
        let parameterList = Option.toList extParam @ (x.ParameterList |> this.TransformParameterList)
        this.TransformMethodDeclarationBase(symbol, parameterList, x.Body, x.ExpressionBody)

    member this.TransformOperatorDeclaration (x: OperatorDeclarationData) : CSharpMethod =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let extParam = this.GetExtensionBlockParameter(symbol, x.Node)
        let parameterList = Option.toList extParam @ (x.ParameterList |> this.TransformParameterList)
        this.TransformMethodDeclarationBase(symbol, parameterList, x.Body, x.ExpressionBody)

    member this.TransformConversionOperatorDeclaration (x: ConversionOperatorDeclarationData) : CSharpMethod =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let parameterList = x.ParameterList |> this.TransformParameterList
        this.TransformMethodDeclarationBase(symbol, parameterList, x.Body, x.ExpressionBody)

    member this.TransformRecordDeclaration (parameterList: ParameterListData option) (baseList: BaseListData option) (members: MemberDeclarationData seq) : _ =
        //let attributeLists = x.AttributeLists |> Seq.map this.TransformAttributeList |> List.ofSeq
        //let typeParameterList = x.TypeParameterList |> Option.map this.TransformTypeParameterList
        let parameterList = parameterList |> Option.map this.TransformParameterList

        match parameterList with
        | Some pl ->
            for p in pl do
                env.Parameters.Add(p.Symbol, (p.ParameterId, p.RefOrOut))
        | None -> ()

        let baseList = baseList |> Option.map this.TransformBaseList
        //let constraintClauses = x.ConstraintClauses |> Seq.map this.TransformTypeParameterConstraintClause |> List.ofSeq
        //let members = x.Members |> Seq.map this.TransformMemberDeclaration |> List.ofSeq

        let positionalFields =
            match parameterList with
            | None -> []
            | Some pl ->
                pl |> List.map (fun p ->
                    let pDef =
                        Hashed {
                            MethodName = "get_" + p.Symbol.Name
                            Parameters = []
                            ReturnType = p.Type
                            Generics = 0
                        }
                    p, pDef
                )   

        let otherFields =
            members |> Seq.collect (fun m ->
                match m with
                | MemberDeclarationData.BaseFieldDeclaration (BaseFieldDeclarationData.FieldDeclaration fDecl) ->
                    fDecl.Declaration.Variables |> Seq.map (fun v ->
                        let vSymbol = env.SemanticModel.GetDeclaredSymbol(v.Node) :?> IFieldSymbol
                        CSharpRecordField (vSymbol, sr.ReadType vSymbol.Type)
                    )
                | MemberDeclarationData.BasePropertyDeclaration (BasePropertyDeclarationData.PropertyDeclaration pDecl) ->
                    let symbol = env.SemanticModel.GetDeclaredSymbol(pDecl.Node)
                    let pDef =
                        Hashed {
                            MethodName = "get_" + symbol.Name
                            Parameters = []
                            ReturnType = sr.ReadType symbol.Type
                            Generics = 0
                        }
                    Seq.singleton (CSharpRecordProperty (symbol, pDef))
                | _ -> 
                    Seq.empty
            )
            |> List.ofSeq

        let baseCall =
            baseList |> Option.bind (
                List.tryPick (
                    function
                    | (typ: Type), Some (bCtor, args, reorder) -> 
                        Some (NonGeneric typ.TypeDefinition, bCtor, args, reorder)
                    | _ -> None
                )
            )
            |> Option.defaultValue Definitions.DefaultRecordBaseCall

        {
            PositionalFields = positionalFields
            OtherFields = otherFields
            BaseCall = baseCall
        }

    member this.TransformParameterList (x: ParameterListData) : list<CSharpParameter> =
        x.Parameters |> Seq.map this.TransformParameter |> List.ofSeq

    member this.TransformParameter (x: ParameterData) : CSharpParameter =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let typ = sr.ReadType symbol.Type
        let defValue = 
            match x.Default with
            | Some defExpr -> Some (this.TransformEqualsValueClause defExpr)
            | None ->
                if symbol.IsOptional then
                    Some (DefaultValueOf typ)
                elif symbol.IsParams then
                    Some (NewArray [])
                else None
        let id =
            match x.Identifier with
            | Some (ParameterIdentifier.IdentifierToken t) -> 
                Id.New(t, opt = Option.isSome defValue)
            | None ->
                Id.New(opt = Option.isSome defValue)
            | Some ParameterIdentifier.ArgListKeyword -> 
                NotSupported "__arglist"
        {
            ParameterId = id
            Symbol = symbol
            DefaultValue = defValue
            Type = typ
            RefOrOut = symbol.RefKind <> RefKind.None
        }

    member this.TransformBaseList (x: BaseListData) : _ =
        let types = x.Types |> Seq.map this.TransformBaseType |> List.ofSeq
        types

    member this.TransformBaseType (x: BaseTypeData) : _ =
        match x with
        | BaseTypeData.SimpleBaseType             x -> this.TransformSimpleBaseType x
        | BaseTypeData.PrimaryConstructorBaseType x -> this.TransformPrimaryConstructorBaseType x

    member this.TransformSimpleBaseType (x: SimpleBaseTypeData) : _ =
        let typ = env.SemanticModel.GetTypeInfo(x.Type.Node).ConvertedType |> sr.ReadType
        typ, None

    member this.TransformPrimaryConstructorBaseType (x: PrimaryConstructorBaseTypeData) : _ =
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        let typ = env.SemanticModel.GetTypeInfo(x.Type.Node).ConvertedType |> sr.ReadType
        let argumentList = x.ArgumentList |> this.TransformArgumentList
        let argumentListWithParamsFix = fixParamArray symbol x.Node argumentList
        let tempVars, args = readReorderedParams argumentListWithParamsFix
        let initTempVars = List.foldBack (fun (v, e) b -> Let (v, e, b)) tempVars
        let bCtor = sr.ReadConstructor symbol

        typ, Some (bCtor, args, initTempVars)

    member this.TransformArrowExpressionClause (x: ArrowExpressionClauseData) : Expression =
        x.Expression |> this.TransformExpression |> this.CopyIfMutableStruct x.Expression.Node

    member this.TransformArrowExpressionClauseAsMethod (meth: IMethodSymbol) (x: ArrowExpressionClauseData) : CSharpMethod =
        let symbol =
            match x.Node.Parent with
            | :? BasePropertyDeclarationSyntax as property ->
                (env.SemanticModel.GetDeclaredSymbol(property) :?> IPropertySymbol).GetMethod
            | _ -> meth
        let extParam = this.GetExtensionBlockParameter(symbol, x.Node, true)
        let parameterList = Option.toList extParam @ (sr.ReadParameters symbol)
        for p in parameterList do
            env.Parameters.Add(p.Symbol, (p.ParameterId, p.RefOrOut))        
        let body = x.Expression |> this.TransformExpression |> this.CopyIfMutableStruct x.Expression.Node
        let rTyp = sr.ReadType meth.ReturnType
        {
            IsStatic = meth.IsStatic
            Parameters = parameterList
            This = if meth.IsStatic then None else env.This 
            Body = if rTyp = VoidType then ExprStatement body else Return body
            IsAsync = meth.IsAsync
            ReturnType = sr.ReadType meth.ReturnType
        }

    member this.TransformReturnStatement (x: ReturnStatementData) : Statement =
        defaultArg (x.Expression |> Option.map (fun e -> this.TransformExpression e |> this.CopyIfMutableStruct e.Node)) Undefined |> Return

    member this.TransformBaseObjectCreationExpression (x: BaseObjectCreationExpressionData) : _ =
        match x with
        | BaseObjectCreationExpressionData.ImplicitObjectCreationExpression x -> this.TransformImplicitObjectCreationExpression x
        | BaseObjectCreationExpressionData.ObjectCreationExpression         x -> this.TransformObjectCreationExpression x

    member this.TransformObjectCreationExpression (x: ObjectCreationExpressionData) : _ =
        let isDelegate = env.SemanticModel.GetTypeInfo(x.Node).Type.TypeKind = TypeKind.Delegate
        if isDelegate then
            let argumentList = defaultArg (x.ArgumentList |> Option.map (this.TransformArgumentList)) []
            match argumentList with
            | [_, lam] -> lam
            | _ -> failwith "Delegate constructor must have a single argument"
        else
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        let typ = sr.ReadNamedType symbol.ContainingType
        let argumentList = defaultArg (x.ArgumentList |> Option.map (this.TransformArgumentList)) []
        let argumentListWithParamsFix = 
            fixParamArray symbol x.Node argumentList @ this.CallerInfoArguments x.Node
        let tempVars, args = readReorderedParams argumentListWithParamsFix
        let ctor =
            Ctor (typ, sr.ReadConstructor symbol, args)
            |> List.foldBack (fun (v, e) b -> Let (v, e, b)) tempVars
        match x.Initializer with
        | Some init ->
            let o = this.NewInitializedVar x.Node
            let initializer = init |> RoslynTransformer(env.WithInitializing(o)).TransformInitializerExpression
            Let(o, ctor, Sequential [initializer; Var o])
        | None -> ctor
        |> withExprSourcePos x.Node

    member this.TransformImplicitObjectCreationExpression (x: ImplicitObjectCreationExpressionData) : _ =
        let isDelegate = env.SemanticModel.GetTypeInfo(x.Node).Type.TypeKind = TypeKind.Delegate
        if isDelegate then
            let argumentList = this.TransformArgumentList x.ArgumentList
            match argumentList with
            | [_, lam] -> lam
            | _ -> failwith "Delegate constructor must have a single argument"
        else
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        let typ = sr.ReadNamedType symbol.ContainingType
        let argumentList = this.TransformArgumentList x.ArgumentList
        let argumentListWithParamsFix =
            fixParamArray symbol x.Node argumentList @ this.CallerInfoArguments x.Node
        let tempVars, args = readReorderedParams argumentListWithParamsFix
        let ctor =
            Ctor (typ, sr.ReadConstructor symbol, args)
            |> List.foldBack (fun (v, e) b -> Let (v, e, b)) tempVars
        match x.Initializer with
        | Some init ->
            let o = this.NewInitializedVar x.Node
            let initializer = init |> RoslynTransformer(env.WithInitializing(o)).TransformInitializerExpression
            Let(o, ctor, Sequential [initializer; Var o])
        | None -> ctor
        |> withExprSourcePos x.Node

    /// The object that gets the members of an initializer. Its type can be more specific than the type of the variable
    /// that gets the object: `ICollection<int> s = new SortedSet<int> { 1 }` calls the `Add` of `SortedSet`
    member this.NewInitializedVar (node: ExpressionSyntax) =
        match env.SemanticModel.GetTypeInfo(node).Type with
        | null -> Id.New()
        | t -> Id.New(typ = sr.ReadType t)

    member this.TransformInitializerExpression (x: InitializerExpressionData) : _ =
        match x.Kind with
        | InitializerExpressionKind.ObjectInitializerExpression
        | InitializerExpressionKind.WithInitializerExpression -> 
            x.Expressions |> Seq.map this.TransformExpression |> List.ofSeq |> Sequential
        | InitializerExpressionKind.CollectionInitializerExpression -> 
            x.Expressions |> Seq.map (fun e -> 
                let item = this.TransformExpression e |> this.CopyIfMutableStruct e.Node
                let addSymbol = 
                    let s = env.SemanticModel.GetCollectionInitializerSymbolInfo(e.Node).Symbol :?> IMethodSymbol
                    // workaround for implicit object creation expression's collection initializer 
                    if isNull s then
                        let iocType = env.SemanticModel.GetTypeInfo(x.Node.Parent).Type
                        let addMethods = iocType.GetMembers("Add").OfType<IMethodSymbol>() |> Array.ofSeq
                        if addMethods.Length = 1 then
                            addMethods.[0]
                        else
                            failwith "Collection initializer for implicit object creation only supported with a non-overloaded Add method"
                    else
                        s
                let cTyp, addM = getTypeAndMethod addSymbol
                match IgnoreExprSourcePos item with
                | ComplexElement cItem ->
                    Call(Some (Var env.Initializing.Value), cTyp, addM, cItem)
                | _ -> Call(Some (Var env.Initializing.Value), cTyp, addM, [item])
            ) |> List.ofSeq |> Sequential
        | InitializerExpressionKind.ArrayInitializerExpression ->
            // an array element is a copy of a mutable struct value, like a variable or a collection item
            let arr = x.Expressions |> Seq.map (fun e -> this.TransformExpression e |> this.CopyIfMutableStruct e.Node) |> List.ofSeq |> NewArray
            // the outermost initializer of a T[,] (rows of arrays): marked with dims = 2, like F#'s Array2D
            let arrayType =
                match x.Node.Parent with
                | :? InitializerExpressionSyntax -> null
                | :? ArrayCreationExpressionSyntax | :? ImplicitArrayCreationExpressionSyntax -> env.SemanticModel.GetTypeInfo(x.Node.Parent).Type
                | _ -> env.SemanticModel.GetTypeInfo(x.Node).ConvertedType
            match arrayType with
            | :? IArrayTypeSymbol as t when t.Rank = 2 ->
                Appl(Global [ "Object"; "assign" ], [ arr; Object [ "dims", MemberKind.Simple, Value (Int 2) ] ], NonPure, Some 2)
            | _ -> arr
        | InitializerExpressionKind.ComplexElementInitializerExpression -> 
            x.Expressions |> Seq.map this.TransformExpression |> List.ofSeq |> ComplexElement
        |> withExprSourcePos x.Node

    member this.TransformAnonymousObjectCreationExpression (x: AnonymousObjectCreationExpressionData) : _ =
        x.Initializers |> Seq.map this.TransformAnonymousObjectMemberDeclarator |> List.ofSeq
        |> Object

    member this.TransformAnonymousObjectMemberDeclarator (x: AnonymousObjectMemberDeclaratorData) : string * MemberKind * Expression =
        let expression = x.Expression |> this.TransformExpression
        let identifierName =
            match x.NameEquals with
            | Some n -> n.Name.Node.Identifier.Text
            | None -> (x.Expression.Node :?> IdentifierNameSyntax).Identifier.Text
        identifierName, MemberKind.Simple, expression

    member this.TransformConstructorDeclaration (x: ConstructorDeclarationData) : _ =
        let parameterList = x.ParameterList |> this.TransformParameterList
        for p in parameterList do
            env.Parameters.Add(p.Symbol, (p.ParameterId, p.RefOrOut))
        let initializer = 
            match x.Initializer with
            | Some i -> Some <| this.TransformConstructorInitializer i
            | _ -> 
                let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
                if symbol.IsStatic then None else
                let bTyp = symbol.ContainingType.BaseType
                if isNull bTyp then None else
                match sr.ReadNamedType bTyp with
                | { Entity = td } when td = Definitions.Obj || td = Definitions.ValueType ->
                    None
                | b ->
                    Some <| BaseInitializer(b, ConstructorInfo.Default(), [], id)
        let body = 
            match x.ExpressionBody |> Option.map this.TransformArrowExpressionClause with
            | Some e -> Some (ExprStatement e)
            | _ ->
                x.Body |> Option.map (this.TransformBlock)
        {
            Parameters = parameterList
            Body = defaultArg body Empty
            Initializer = initializer
        }

    member this.TransformConstructorInitializer (x: ConstructorInitializerData) : _ =
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        let argumentList = x.ArgumentList |> this.TransformArgumentList
        let argumentListWithParamsFix = fixParamArray symbol x.Node argumentList @ this.CallerInfoArguments x.Node
        let tempVars, args = readReorderedParams argumentListWithParamsFix
        let initTempVars = List.foldBack (fun (v, e) b -> Let (v, e, b)) tempVars
        match x.Kind with
        | ConstructorInitializerKind.BaseConstructorInitializer -> 
            BaseInitializer (sr.ReadNamedType symbol.ContainingType, sr.ReadConstructor symbol, args, initTempVars)
        | ConstructorInitializerKind.ThisConstructorInitializer -> 
            ThisInitializer (sr.ReadConstructor symbol, args, initTempVars)

    member this.TransformAccessorDeclaration (x: AccessorDeclarationData) : _ =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let returnType = sr.ReadType symbol.ReturnType
        let extParam = this.GetExtensionBlockParameter(symbol, x.Node)
        let parameterList = Option.toList extParam @ sr.ReadParameters symbol
        for p in parameterList do
            env.Parameters.Add(p.Symbol, (p.ParameterId, p.RefOrOut))
        let body = 
            match x.ExpressionBody |> Option.map this.TransformArrowExpressionClause with
            | Some e -> 
                match x.Kind with 
                | AccessorDeclarationKind.GetAccessorDeclaration ->
                    Some (Return e)
                | _ ->
                    Some (ExprStatement e)
            | _ ->
                x.Body |> Option.map (this.TransformBlock)
        match x.Kind with
        | AccessorDeclarationKind.GetAccessorDeclaration      
        | AccessorDeclarationKind.SetAccessorDeclaration 
        | AccessorDeclarationKind.InitAccessorDeclaration -> 
            let body =
                match body with
                | Some b -> b
                | _ ->
                    let pr = symbol.AssociatedSymbol :?> IPropertySymbol
                    let typ = sr.ReadNamedType symbol.ContainingType
                    let backingfield = env.BackingField.Value
                    if pr.IsStatic then 
                        match x.Kind with 
                        | AccessorDeclarationKind.GetAccessorDeclaration ->     
                            Return <| FieldGet(None, typ, backingfield.Name)
                        | AccessorDeclarationKind.SetAccessorDeclaration 
                        | AccessorDeclarationKind.InitAccessorDeclaration -> 
                            let v = parameterList.Head.ParameterId
                            ExprStatement <| FieldSet(None, typ, backingfield.Name, Var v)
                        | _ -> failwith "impossible"
                    else
                        match x.Kind with 
                        | AccessorDeclarationKind.GetAccessorDeclaration ->     
                            Return <| FieldGet(Some (Var env.This.Value), typ, backingfield.Name)
                        | AccessorDeclarationKind.SetAccessorDeclaration 
                        | AccessorDeclarationKind.InitAccessorDeclaration -> 
                            let v = parameterList.Head.ParameterId
                            ExprStatement <| FieldSet(Some (Var env.This.Value), typ, backingfield.Name, Var v)
                        | _ -> failwith "impossible"
            {
                IsStatic = symbol.IsStatic
                Parameters = parameterList
                This = if symbol.IsStatic then None else env.This 
                Body = body
                IsAsync = symbol.IsAsync
                ReturnType = returnType
            }
        | AccessorDeclarationKind.AddAccessorDeclaration
        | AccessorDeclarationKind.RemoveAccessorDeclaration ->
            {
                IsStatic = symbol.IsStatic
                Parameters = parameterList
                This = if symbol.IsStatic then None else env.This 
                Body = body.Value
                IsAsync = symbol.IsAsync
                ReturnType = returnType
            }
        | AccessorDeclarationKind.UnknownAccessorDeclaration -> TODO x

    member this.TransformWhileStatement (x: WhileStatementData) : _ =
        let condition = x.Condition |> this.TransformExpression
        let statement = x.Statement |> this.TransformStatement
        While(condition, statement)
        |> withStatementSourcePos x.Node

    member this.TransformDoStatement (x: DoStatementData) : _ =
        let statement = x.Statement |> this.TransformStatement
        let condition = x.Condition |> this.TransformExpression
        DoWhile(statement, condition)
        |> withStatementSourcePos x.Node

    member this.TransformForStatement (x: ForStatementData) : _ =
        let declaration = x.Declaration |> Option.map (this.TransformVariableDeclaration)
        let initializers = x.Initializers |> Seq.map (this.TransformExpression) |> List.ofSeq
        let condition = x.Condition |> Option.map (this.TransformExpression)
        let incrementors = x.Incrementors |> Seq.map (this.TransformExpression) |> List.ofSeq
        let statement = x.Statement |> this.TransformStatement
        let init = 
            match initializers with
            | [] -> None 
            | [i] -> Some i 
            | init -> Some (Sequential init)
        let incr =
            match incrementors with
            | [] -> None 
            | [i] -> Some i 
            | init -> Some (Sequential init)
        let loop = For(init, condition, incr, statement)
        match declaration with
        | Some d ->
            Block ((d |> List.map VarDeclaration) @ [ loop ])
        | None -> 
            loop
        |> withStatementSourcePos x.Node

    member this.TransformIncrOrDecr (node : ExpressionSyntax, opNode : ExpressionSyntax, operand, isPostfix) =
        let rec transform operand =
            match IgnoreExprSourcePos operand with
            | Let(v, value, body) -> Let(v, value, transform body)
            | _ -> this.TransformIncrOrDecrValue(node, opNode, operand, isPostfix)
        transform operand

    member this.TransformIncrOrDecrValue (node : ExpressionSyntax, opNode : ExpressionSyntax, operand, isPostfix) =
        let symbol = env.SemanticModel.GetSymbolInfo(node).Symbol :?> IMethodSymbol
        let typ, meth = getTypeAndMethod symbol
        let e = IgnoreExprSourcePos operand
        let opT = env.SemanticModel.GetTypeInfo(opNode).Type
        let opTyp = 
            match opT |> sr.ReadType with
            | ConcreteType ct ->
                if symbol.MethodKind = MethodKind.BuiltinOperator then
                    ct
                else 
                    typ
            | _ -> typ
        let direct =
            let getOp() =
                if meth.Entity.Value.MethodName = "op_Increment" then
                    if isPostfix then 
                        MutatingUnaryOperator.``()++``
                    else
                        MutatingUnaryOperator.``++()``
                else
                    if isPostfix then 
                        MutatingUnaryOperator.``()--``
                    else
                        MutatingUnaryOperator.``--()``
            if typ = opTyp && (numericTypes.Contains typ.Entity.Value.FullName || opT.TypeKind = TypeKind.Enum) && not (incrNeedsWrap opT) then
                match e with
                | Var _ 
                | ItemGet _ 
                //| FieldGet _ when not conversion.IsUserDefined ->
                | FieldGet _ -> // prob not necessary
                    MutatingUnary(getOp(), operand) |> Some
                | _ -> None
            else None
        match direct with
        | Some d -> d |> withExprSourcePos node
        | _ ->
        let opOverload =
            if not symbol.IsStatic then
                if meth.Entity.Value.Parameters.Length = 0 then
                    // instance operator overload
                    Call (Some operand, typ, meth, []) |> Some
                elif not (isNull symbol.AssociatedExtensionImplementation) && meth.Entity.Value.Parameters.Length = 1 then
                    // extension operator overload
                    Call (None, typ, meth, [operand]) |> Some                
                else 
                    None
            else
                None
        match opOverload with
        | Some o -> o |> withExprSourcePos node
        | _ ->
        let convGet, convSet, callOp = 
            if not (isNull opT) && opT.SpecialType = SpecialType.System_Char then
                // c++ on a char (a one-character string): the next or previous UTF-16 code unit
                let op = if meth.Entity.Value.MethodName = "op_Increment" then BinaryOperator.``+`` else BinaryOperator.``-``
                id, id, (fun value ->
                    Appl(Global [ "String"; "fromCharCode" ],
                        [ Binary(Appl(ItemGet(value, Value (String "charCodeAt"), Pure), [ Value (Int 0) ], Pure, None), op, Value (Int 1)) ], Pure, Some 1))
            elif not (isNull opT) && (opT.SpecialType = SpecialType.System_Decimal || isNullableDecimal opT) then
                // d++ on a decimal: d + 1m
                let decimalOp =
                    Method {
                        MethodName = if meth.Entity.Value.MethodName = "op_Increment" then "op_Addition" else "op_Subtraction"
                        Parameters = [ NonGenericType Definitions.Decimal; NonGenericType Definitions.Decimal ]
                        ReturnType = NonGenericType Definitions.Decimal
                        Generics = 0
                    }
                let callOp value = Call(None, NonGeneric Definitions.Decimal, NonGeneric decimalOp, [ value; Value (Decimal 1m) ])
                id, id, (if isNullableDecimal opT then (fun value -> liftDecimalUnary value callOp) else callOp)
            elif symbol.IsImplicitlyDeclared && not (numericTypes.Contains opTyp.Entity.Value.FullName) && opT.TypeKind <> TypeKind.Enum then
                // synthetic method, try to find conversions
                let realOpType =
                    incrOrDecrAutoConvertTypes |> Seq.tryPick (fun t ->
                        let tt = env.SemanticModel.Compilation.GetSpecialType(t)
                        match tryGetImplicitConversionMethod opT tt, tryGetImplicitConversionMethod tt opT with
                        | Some (_, getCm), Some (_, setCm) -> Some (getCm, setCm, tt)
                        | _ -> None
                    )
                match realOpType with
                | None ->
                    failwith "Could not find implicit conversions for operator"
                | Some (getCm, setCm, realOpT) ->
                    let realOpTyp = sr.ReadNamedType realOpT
                    let realOpMeth = 
                        Method { 
                            meth.Entity.Value with
                                Parameters = [ ConcreteType realOpTyp ]
                                ReturnType = ConcreteType realOpTyp
                        }
                    (fun value -> Call(None, opTyp, getCm, [value])),
                    (fun value -> Call(None, opTyp, setCm, [value])),
                    (fun value -> Call(None, realOpTyp, NonGeneric realOpMeth, [ value ]))
            else
                id, id, (fun value -> Call(None, opTyp, meth, [ value ]) |> (if incrNeedsWrap opT then wrapIntegral opT else id))
        let withResultValue alwaysSaveValue right makeExpr =
            let isValueNeeded = not (node.Parent :? ExpressionStatementSyntax)
            let rv = Id.New () // right side value stored for chaining
            if isValueNeeded then
                if isPostfix then
                    Sequential [ NewVar (rv, right); makeExpr (callOp (Var rv |> convGet) |> convSet); Var rv ]
                elif alwaysSaveValue then
                    Sequential [ makeExpr (NewVar (rv, callOp (right |> convGet) |> convSet)); Var rv ]
                else
                    makeExpr (callOp (right |> convGet) |> convSet)
            else
                makeExpr (callOp (right |> convGet) |> convSet)   
        match e with
        | Var v ->
            withResultValue false operand <| fun rv -> VarSet(v, rv)
        | ItemGet(o, i, _) ->
            let ov = Id.New ()
            let iv = Id.New ()
            let result =
                withResultValue false (ItemGet(Var ov, Var iv, NoSideEffect)) <| fun rv -> 
                    ItemSet(Var ov, Var iv, rv)
            Let(ov, o, Let(iv, i, result))
        | FieldGet(o, t, f) ->
            match o with
            | Some o ->
                let ov = Id.New ()
                let result =
                    withResultValue false (FieldGet(Some (Var ov), t, f)) <| fun rv ->
                        FieldSet(Some (Var ov), t, f, rv)
                Let(ov, o, result)
            | _ ->
                withResultValue false operand <| fun rv -> FieldSet(None, t, f, rv)
        | Application(ItemGet (r, Value (String "get"), _), [], _) ->
            withResultValue true operand <| SetRef r
        | Call (thisOpt, typ, getter, args) ->
            let bindings = ResizeArray<Id * Expression>()
            let cache expression =
                let id = Id.New(mut = false)
                bindings.Add(id, expression)
                Var id
            let target = thisOpt |> Option.map cache
            let args = args |> List.map cache
            let value = Call(target, typ, getter, args)
            let result =
                withResultValue true value <| fun rv ->
                    Call(target, typ, setterOf getter, args @ [rv])
            List.foldBack (fun (v, e) body -> Let(v, e, body)) (List.ofSeq bindings) result
        | _ -> failwithf "ref argument has unexpected form: %+A" e     
        |> withExprSourcePos node
                                                   
    member this.TransformPostfixUnaryExpression (x: PostfixUnaryExpressionData) : _ =
        let operand = x.Operand |> this.TransformExpression
        match x.Kind with
        | PostfixUnaryExpressionKind.PostIncrementExpression 
        | PostfixUnaryExpressionKind.PostDecrementExpression ->
            this.TransformIncrOrDecr(x.Node, x.Operand.Node, operand, true)
        | PostfixUnaryExpressionKind.SuppressNullableWarningExpression ->
            operand

    member this.TransformPrefixUnaryExpression (x: PrefixUnaryExpressionData) : _ =
        let operand = x.Operand |> this.TransformExpression
        match x.Kind with
        | PrefixUnaryExpressionKind.PreIncrementExpression
        | PrefixUnaryExpressionKind.PreDecrementExpression ->
            this.TransformIncrOrDecr(x.Node, x.Operand.Node, operand, false)
        | PrefixUnaryExpressionKind.IndexExpression ->
            // ^n
            this.NewIndex(operand, true)
        | _ ->
            let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
            let typ = sr.ReadNamedType symbol.ContainingType
            let ma = symbol.TypeArguments |> Seq.map (sr.ReadType) |> List.ofSeq
            let meth = Generic (sr.ReadMethod symbol) ma
            if isNullableDecimal (env.SemanticModel.GetTypeInfo(x.Operand.Node).Type) then
                liftDecimalUnary operand (fun v -> Call(None, typ, meth, [ v ]))
            else
                Call(None, typ, meth, [ operand ])
            |> fun e ->
                if x.Kind = PrefixUnaryExpressionKind.UnaryMinusExpression && symbol.MethodKind = MethodKind.BuiltinOperator then
                    wrapIntegral (env.SemanticModel.GetTypeInfo(x.Node).Type) e
                else e
            |> withExprSourcePos x.Node
    
    member this.TransformUsingStatement (x: UsingStatementData) : _ =
        let declaration = x.Declaration |> Option.map (this.TransformVariableDeclaration)
        let expression = x.Expression |> Option.map (this.TransformExpression)
        let statement = x.Statement |> this.TransformStatement
        let isAsync = x.Node.AwaitKeyword.Kind() <> SyntaxKind.None
        
        let disp e =
            Call(
                Some e,
                NonGeneric Definitions.IDisposable,
                NonGeneric Definitions.IDisposableDispose,
                []            
            )

        let adisp e =
            Call(
                Some e,
                NonGeneric Definitions.IAsyncDisposable,
                NonGeneric Definitions.IAsyncDisposableDisposeAsync,
                []
            )

        match declaration with
        | Some d ->
            if isAsync then
                Block [
                    for ve in d -> VarDeclaration ve
                    yield statement
                    for v, _ in d -> ExprStatement <| Await (adisp (Var v))
                ]
            else
                Block [
                    for ve in d -> VarDeclaration ve
                    yield TryFinally(statement, ExprStatement <| Sequential (d |> List.map (fun (v, _) -> disp (Var v))))
                ]
        | _ ->
            let v = Id.New("$using")
            if isAsync then
                Block [
                    VarDeclaration (v, expression.Value)
                    statement
                    ExprStatement <| Await (adisp (Var v))
                ]
            else
                Block [
                    VarDeclaration (v, expression.Value)
                    TryFinally(statement, ExprStatement <| disp (Var v))
                ]

    member this.TransformTryStatement (x: TryStatementData) : _ =
        let block = x.Block |> this.TransformBlock
        let err = Id.New "err"
        let catches = x.Catches |> Seq.map (RoslynTransformer(env.WithCaught(err)).TransformCatchClause) |> List.ofSeq
        let body =
            if List.isEmpty catches then None else
            if catches |> List.exists (fst >> Option.isSome) then
                // an exception that no clause matches is thrown again
                Some err,
                Throw (Var err) |> List.foldBack (fun catch else_ -> 
                    match catch with
                    | Some cond, cbody -> If (cond, cbody, else_)
                    | None, cBody -> cBody
                ) catches
            else
                let cbody = List.head catches |> snd
                // the variable is used by `catch (Exception e)` and `throw;`
                (if CountVarOccurence(err).GetForStatement(cbody) > 0 then Some err else None), cbody
            |> Some

        let finally_ = x.Finally |> Option.map (this.TransformFinallyClause)
        let tryWith =
            match body with
            | Some (err, b) ->
                TryWith(block, err, b)
            | None -> block
        match finally_ with
        | Some f -> TryFinally(tryWith, f)
        | None -> tryWith  
        |> withStatementSourcePos x.Node

    member this.TransformCatchClause (x: CatchClauseData) : _ =
        let declaration = x.Declaration |> Option.map (this.TransformCatchDeclaration)
        match declaration with
        | Some (symbolOpt, typ) ->
            let err = env.Caught.Value    
            symbolOpt |> Option.iter (fun symbol -> env.Vars.Add(symbol, err))
            let filter = x.Filter |> Option.map (this.TransformCatchFilterClause)
            let isAnyException =
                match typ with
                | ConcreteType { Entity = e } -> e.Value.FullName = "System.Exception"
                | _ -> false
            let cond = 
                // JavaScript code can throw values that are not an Error
                if isAnyException then filter else
                let typeCheck = TypeCheck(Var err, typ) 
                match filter with
                | Some f -> Some (Conditional(typeCheck, f, Value (Bool false)))
                | None -> Some typeCheck
            let block = x.Block |> this.TransformBlock
            cond, block
        | None ->
            let filter = x.Filter |> Option.map (this.TransformCatchFilterClause)
            let block = x.Block |> this.TransformBlock
            filter, block        

    member this.TransformCatchDeclaration (x: CatchDeclarationData) : _ =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let typ = env.SemanticModel.GetTypeInfo(x.Type.Node).Type
        Option.ofObj symbol, sr.ReadType typ

    member this.TransformCatchFilterClause (x: CatchFilterClauseData) : _ =
        x.FilterExpression |> this.TransformExpression

    member this.TransformFinallyClause (x: FinallyClauseData) : _ =
        x.Block |> this.TransformBlock

    member this.TransformForEach (varSet, expression, statement, info: ForEachStatementInfo, isAsync) =
        let callWithArgs e m args =
            let typ, meth = getTypeAndMethod m
            Call(Some e, typ, meth, args)

        let call e m =
            callWithArgs e m []

        let en = Id.New ()
        let getEnumeratorArgs =
            if isAsync then
                info.GetEnumeratorMethod.Parameters
                |> Seq.map (fun p -> DefaultValueOf (sr.ReadType p.Type))
                |> List.ofSeq
            else
                []
        let moveNext = call (Var en) info.MoveNextMethod
        let loop =
            While(
                (if isAsync then Await moveNext else moveNext),
                Block [
                    ExprStatement <| varSet (call (Var en) info.CurrentProperty.GetMethod)
                    statement
                ]
            )
        let dispose =
            match Option.ofObj info.DisposeMethod with
            | Some disposeMethod ->
                let enTyp = info.GetEnumeratorMethod.ReturnType
                // a non-generic IEnumerator is disposed as an IDisposable: say so for TypeScript
                let enExpr =
                    let dTyp = disposeMethod.ContainingType
                    if SymbolEqualityComparer.Default.Equals(enTyp, dTyp) || enTyp.AllInterfaces |> Seq.exists (fun i -> SymbolEqualityComparer.Default.Equals(i, dTyp)) then
                        Var en
                    else
                        let objTyp = NonGenericType Definitions.Obj
                        Coerce(Coerce(Var en, sr.ReadType enTyp, objTyp), objTyp, sr.ReadType dTyp)
                let d = call enExpr disposeMethod
                ExprStatement <| if isAsync then Await d else d
            | None ->
                Empty
        Block [
            yield VarDeclaration (en, callWithArgs expression info.GetEnumeratorMethod getEnumeratorArgs)
            if isAsync then
                yield loop
                yield dispose
            else
                yield TryFinally(loop, dispose)
        ]        

    member this.TransformForEachStatement (x: ForEachStatementData) : _ =
        let info = env.SemanticModel.GetForEachStatementInfo(x.Node)
        let isAsync = x.Node.AwaitKeyword.Kind() <> SyntaxKind.None
        let expression = x.Expression |> this.TransformExpression
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let v = Id.New symbol.Name
        env.Vars.Add(symbol, v)
        let statement = x.Statement |> this.TransformStatement
        let isArray =
            match env.SemanticModel.GetTypeInfo(x.Expression.Node).Type with
            | :? IArrayTypeSymbol as a -> a.Rank = 1
            | _ -> false
        // await, yield and jumps inside need the enumerator loop, as the state machines do not support for...of
        let hasAwaitYieldOrJump () =
            let mutable found = false
            { new Visitor() with
                override this.VisitAwait _ = found <- true
                override this.VisitYield _ = found <- true
                override this.VisitGoto _ = found <- true
                override this.VisitBreak l = if Option.isSome l then found <- true
                override this.VisitContinue l = if Option.isSome l then found <- true
            }.VisitStatement statement
            found
        let isLabeled = x.Node.Parent :? LabeledStatementSyntax
        if isArray && not isAsync && not isLabeled && not (hasAwaitYieldOrJump ()) then
            ForOf (v, expression, statement, false)
            |> withStatementSourcePos x.Node
        else
        this.TransformForEach ((fun c -> NewVar(v, c)), expression, statement, info, isAsync)
        |> withStatementSourcePos x.Node

    member this.TransformForEachVariableStatement (x: ForEachVariableStatementData) : _ =
        let info = env.SemanticModel.GetForEachStatementInfo(x.Node)
        let isAsync = x.Node.AwaitKeyword.Kind() <> SyntaxKind.None
        let variable = x.Variable |> this.TransformExpression
        let expression = x.Expression |> this.TransformExpression
        let statement = x.Statement |> this.TransformStatement
        let varSet c = this.PatternSet(variable, c, Some info.ElementType, Deconstruction.OfInfo(env.SemanticModel.GetDeconstructionInfo(x.Node)))
        this.TransformForEach (varSet, expression, statement, info, isAsync)
        |> withStatementSourcePos x.Node

    member this.TransformCommonForEachStatement (x: CommonForEachStatementData) : _ =
        match x with
        | CommonForEachStatementData.ForEachStatement         x -> this.TransformForEachStatement x
        | CommonForEachStatementData.ForEachVariableStatement x -> this.TransformForEachVariableStatement x

    member this.TransformAnonymousFunctionExpression (x: AnonymousFunctionExpressionData) : _ =
        match x with
        | AnonymousFunctionExpressionData.LambdaExpression          x -> this.TransformLambdaExpression x
        | AnonymousFunctionExpressionData.AnonymousMethodExpression x -> this.TransformAnonymousMethodExpression x

    member this.TransformLambdaExpression (x: LambdaExpressionData) : _ =
        match x with
        | LambdaExpressionData.SimpleLambdaExpression        x -> this.TransformSimpleLambdaExpression x
        | LambdaExpressionData.ParenthesizedLambdaExpression x -> this.TransformParenthesizedLambdaExpression x

    member this.TransformAnonymousMethodExpression (x: AnonymousMethodExpressionData) : _ =
        let parameterList = x.ParameterList |> Option.map this.TransformParameterList
        let ids =
            parameterList |> Option.defaultValue [] |> List.map (fun p -> 
                let id = Id.New p.ParameterId.Name.Value
                env.Parameters.Add(p.Symbol, (id, p.RefOrOut))
                id
            )    
        let block = x.Block |> this.TransformBlock
        let expressionBody = x.ExpressionBody |> Option.map (fun b -> this.TransformExpression b |> this.CopyIfMutableStruct b.Node)
        let body =
            match expressionBody with
            | Some b -> Return b
            | _ -> block
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        let ret = Some (sr.ReadType symbol.ReturnType)
        Function(ids, None, ret, this.FunctionBody(symbol, body))

    member this.TransformSimpleLambdaExpression (x: SimpleLambdaExpressionData) : _ =
        let parameter = x.Parameter |> this.TransformParameter
        let id = Id.New parameter.ParameterId.Name.Value              
        env.Parameters.Add(parameter.Symbol, (id, parameter.RefOrOut))
        let block = x.Block |> Option.map this.TransformBlock
        let expressionBody = x.ExpressionBody |> Option.map (fun b -> this.TransformExpression b |> this.CopyIfMutableStruct b.Node)
        let body =
            match expressionBody with
            | Some b -> Return b
            | _ -> block.Value
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        let ret = Some (sr.ReadType symbol.ReturnType)
        Function([id], None, ret, this.FunctionBody(symbol, body))
    
    member this.TransformParenthesizedLambdaExpression (x: ParenthesizedLambdaExpressionData) : _ =
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        //let parameterList = sr.ReadParameters symbol
        let parameterList = x.ParameterList |> this.TransformParameterList
        let ids =
            parameterList |> List.map (fun p -> 
                let id = Id.New p.ParameterId.Name.Value
                env.Parameters.Add(p.Symbol, (id, p.RefOrOut))
                id
            )    
        let block = x.Block |> Option.map this.TransformBlock
        let expressionBody = x.ExpressionBody |> Option.map (fun b -> this.TransformExpression b |> this.CopyIfMutableStruct b.Node)
        let body =
            match expressionBody with
            | Some b -> Return b
            | _ -> block.Value
        let ret = Some (sr.ReadType symbol.ReturnType)
        Function(ids, None, ret, this.FunctionBody(symbol, body))

    member this.TransformInstanceExpression (x: InstanceExpressionData) : _ =
        match x with
        | InstanceExpressionData.ThisExpression x -> Var env.This.Value
        | InstanceExpressionData.BaseExpression x ->
            // `super` only has the methods and accessors, the fields of the base class are on `this`
            let isField =
                match x.Node.Parent with
                | :? MemberAccessExpressionSyntax as ma when ma.Expression = x.Node ->
                    match env.SemanticModel.GetSymbolInfo(ma).Symbol with
                    | :? IFieldSymbol -> true
                    | :? IPropertySymbol as p -> sr.IsFieldProperty p
                    | _ -> false
                | _ -> false
            if isField then Var env.This.Value else Base
        |> withExprSourcePos x.Node

    member this.TransformMemberAccess (node: ExpressionSyntax, expr: option<ExpressionData>, name: SimpleNameData) =
        let symbol = env.SemanticModel.GetSymbolInfo(node).Symbol
        let getExpression() =
            if symbol.IsStatic then
                None
            else
                match expr with
                | Some e -> this.TransformExpression e
                | _ -> Var env.Conditional.Value
                |> Some
        match symbol with
        | :? IPropertySymbol as symbol ->
            if symbol.ContainingType.IsAnonymousType then
                ItemGet(getExpression().Value, Value (String (symbol.Name)), NoSideEffect)
            else
                call (getMethodOf symbol) (getExpression()) [] // TODO property indexers
        | :? IMethodSymbol as symbol ->
            // TODO: this works for invocations but not always
            let expression = getExpression()
            let conv = env.SemanticModel.GetConversion(node)
            if not conv.Exists || conv.IsIdentity then 
                // if its static, left side has no real expression information
                defaultArg expression Undefined
            elif conv.IsMethodGroup then
                let typ, meth = getTypeAndMethod symbol
                NewDelegate(expression, typ, meth)
            else failwithf "this.TransformIdentifierName: unhandled IMethodSymbol conversion: %A" conv 
        | :? IFieldSymbol as symbol ->
            let field =
                match symbol.CorrespondingTupleField with
                | null -> symbol
                | f -> f
            if Option.isSome expr && field.IsConst then
                getConstantValueOfExpression node 
            elif symbol.ContainingType.IsTupleType && Option.isSome (tupleElementIndex symbol) then
                // value tuples are arrays, reading an element as an array item keeps it assignable
                let expression = getExpression()
                ItemGet(expression.Value, Value (Int (tupleElementIndex symbol).Value), NoSideEffect)
            else
                let expression = getExpression()
                let typ = sr.ReadNamedType field.ContainingType
                let f = field.Name
                FieldGet(expression, typ, f)
        | :? IEventSymbol as symbol ->
            let expression = getExpression()
            let typ = sr.ReadNamedType symbol.ContainingType
            let f = symbol.Name
            FieldGet(expression, typ, f)
        | null ->
            let expression =
                match expr with
                | Some e -> this.TransformExpression e
                | _ -> Var env.Conditional.Value
            ItemGet(expression, Value (String name.Node.Identifier.Text), NonPure)
        | _ ->
            failwith "member access not handled: not property, event, method or field"      
        |> withExprSourcePos node

    member this.TransformMemberAccessExpression (x: MemberAccessExpressionData) : _ =
        this.TransformMemberAccess(x.Node, Some x.Expression, x.Name)

    member this.TransformConditionalAccessExpression (x: ConditionalAccessExpressionData) : _ =
        let expression = x.Expression |> this.TransformExpression
        let id = Id.New ()
        let whenNotNull = x.WhenNotNull |> RoslynTransformer(env.WithConditional(id)).TransformExpression
        Let (id, expression, Conditional(Var id ^== Value Null, Value Null, whenNotNull))

    member this.TransformMemberBindingExpression (x: MemberBindingExpressionData) : _ =
        this.TransformMemberAccess(x.Node, None, x.Name)

    member this.TransformElementBindingExpression (x: ElementBindingExpressionData) : _ =
        this.TransformElementAccess(x.Node, None, x.ArgumentList)

    member this.TransformArrayCreationExpression (x: ArrayCreationExpressionData) : _ =
        // a T[,] is an array of row arrays marked with dims = 2, like F#'s Array2D
        let markRank2 (e: Expression) =
            match env.SemanticModel.GetTypeInfo(x.Node).Type with
            | :? IArrayTypeSymbol as t when t.Rank = 2 ->
                Appl(Global [ "Object"; "assign" ], [ e; Object [ "dims", MemberKind.Simple, Value (Int 2) ] ], NonPure, Some 2)
            | _ -> e
        match x.Initializer with
        | Some i -> this.TransformInitializerExpression i
        | None ->
            // new T[n]: n default values
            match env.SemanticModel.GetTypeInfo(x.Node).Type with
            | :? IArrayTypeSymbol as t when t.Rank = 1 && x.Node.Type.RankSpecifiers.Count > 0 ->
                match List.ofSeq x.Node.Type.RankSpecifiers[0].Sizes with
                | [ size ] when not (size :? OmittedArraySizeExpressionSyntax) ->
                    let size = this.TransformExpression (ExpressionData.FromNode size)
                    let def = DefaultValueOf (sr.ReadType t.ElementType)
                    if isMutableStruct t.ElementType || t.ElementType.IsTupleType then
                        // a separate value for each element
                        Appl(Global [ "Array"; "from" ], [ Object [ "length", MemberKind.Simple, size ]; Function([], None, None, Return def) ], NonPure, Some 2)
                    else
                        let arr = New(Global [ "Array" ], [], [ size ])
                        Appl(ItemGet(arr, Value (String "fill"), NonPure), [ def ], NonPure, Some 1)
                | _ -> NewArray []
            | :? IArrayTypeSymbol as t when t.Rank = 2 && x.Node.Type.RankSpecifiers.Count > 0 ->
                // new T[n, m]: n rows of m default values
                match List.ofSeq x.Node.Type.RankSpecifiers[0].Sizes with
                | [ n; m ] when not (n :? OmittedArraySizeExpressionSyntax) ->
                    let n = this.TransformExpression (ExpressionData.FromNode n)
                    let m = this.TransformExpression (ExpressionData.FromNode m)
                    let def = DefaultValueOf (sr.ReadType t.ElementType)
                    let mv = Id.New(mut = false)
                    let row =
                        if isMutableStruct t.ElementType || t.ElementType.IsTupleType then
                            Appl(Global [ "Array"; "from" ], [ Object [ "length", MemberKind.Simple, Var mv ]; Function([], None, None, Return def) ], NonPure, Some 2)
                        else
                            Appl(ItemGet(New(Global [ "Array" ], [], [ Var mv ]), Value (String "fill"), NonPure), [ def ], NonPure, Some 1)
                    Let(mv, m,
                        Appl(Global [ "Array"; "from" ], [ Object [ "length", MemberKind.Simple, n ]; Function([], None, None, Return row) ], NonPure, Some 2))
                    |> markRank2
                | _ -> NewArray [] |> markRank2
            | _ -> NewArray []

    member this.TransformImplicitArrayCreationExpression (x: ImplicitArrayCreationExpressionData) : _ =
        let initializer = x.Initializer |> this.TransformInitializerExpression
        initializer

    member this.TransformAwaitExpression (x: AwaitExpressionData) : _ =
        let expression = x.Expression |> this.TransformExpression
        Await expression
        |> withExprSourcePos x.Node

    member this.TransformContinueStatement (x: ContinueStatementData) : _ =
        match x.Name with
        | Some name ->
            let symbol = env.SemanticModel.GetSymbolInfo(name.Node).Symbol :?> ILabelSymbol
            Goto (env.GetJumpLabels symbol |> snd)
        | None -> Continue None
        |> withStatementSourcePos x.Node

    member this.TransformThrowStatement (x: ThrowStatementData) : _ =
        let expression = x.Expression |> Option.map (this.TransformExpression)
        match expression with
        | Some e -> Throw e
        | None -> Throw (Var env.Caught.Value)
        |> withStatementSourcePos x.Node

    member this.TransformThrowExpression (x: ThrowExpressionData) : _ =
        let expression = x.Expression |> this.TransformExpression
        StatementExpr(Throw expression, None) 
        |> withExprSourcePos x.Node

    member this.TransformYieldStatement (x: YieldStatementData) : _ =
        let expression = x.Expression |> Option.map (fun e -> this.TransformExpression e |> this.CopyIfMutableStruct e.Node)
        Yield expression
        |> withStatementSourcePos x.Node

    member this.TransformMakeRefExpression (x: MakeRefExpressionData) : _ =
        let expression = x.Expression |> this.TransformExpression
        TODO x

    member this.TransformRefTypeExpression (x: RefTypeExpressionData) : _ =
        let expression = x.Expression |> this.TransformExpression
        TODO x

    member this.TransformRefValueExpression (x: RefValueExpressionData) : _ =
        let expression = x.Expression |> this.TransformExpression
        let typ = x.Type |> this.TransformType
        TODO x

    member this.TransformDefaultExpression (x: DefaultExpressionData) : _ =
        let typ = env.SemanticModel.GetTypeInfo(x.Type.Node).Type |> sr.ReadType
        DefaultValueOf typ

    member this.TransformCastExpression (x: CastExpressionData) : _ =
        // TODO type check
//        let typ = env.SemanticModel.GetTypeInfo(x.Type.Node).Type |> sr.ReadType
        let expression = x.Expression |> this.TransformExpression
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        if isNull symbol then 
            let fromTyp = env.SemanticModel.GetTypeInfo(x.Expression.Node).Type |> sr.ReadType
            let toTyp = env.SemanticModel.GetTypeInfo(x.Type.Node).Type |> sr.ReadType
            let toSymbol = env.SemanticModel.GetTypeInfo(x.Type.Node).Type
            let conv = if isNull toSymbol then Unchecked.defaultof<_> else env.SemanticModel.ClassifyConversion(x.Expression.Node, toSymbol, true)
            // a downcast to a class of this compilation, or unboxing to a number, bool or string:
            // checked like .NET, InvalidCastException when the value has another type
            let checkedCast =
                not (isNull toSymbol) && conv.Exists && conv.IsExplicit &&
                (   (conv.IsReference && toSymbol.TypeKind = TypeKind.Class
                     && not (match toSymbol with :? INamedTypeSymbol as nt -> nt.IsGenericType | _ -> true)
                     && SymbolEqualityComparer.Default.Equals(toSymbol.ContainingAssembly, env.SemanticModel.Compilation.Assembly))
                 || (conv.IsUnboxing &&
                        match toSymbol.SpecialType with
                        | SpecialType.System_Boolean | SpecialType.System_Byte | SpecialType.System_SByte
                        | SpecialType.System_Int16 | SpecialType.System_UInt16 | SpecialType.System_Int32
                        | SpecialType.System_UInt32 | SpecialType.System_Double -> true
                        | _ -> false))
            if checkedCast then
                let v = Id.New(mut = false)
                let invalidCast =
                    Ctor(
                        NonGeneric (TypeDefinition { Assembly = "netstandard"; FullName = "System.InvalidCastException" }),
                        Constructor { CtorParameters = [ NonGenericType Definitions.String ] },
                        [ Value (String ("Unable to cast object to type '" + toSymbol.ToDisplayString() + "'.")) ])
                let checkedExpr =
                    Let(v, expression,
                        Conditional((Var v ^== Value Null) ^|| TypeCheck(Var v, toTyp), Var v, StatementExpr(Throw invalidCast, None)))
                // typed as the target type in TypeScript output
                Coerce(checkedExpr, fromTyp, toTyp)
            else
            match fromTyp, toTyp with
            | ConcreteType { Generics = []; Entity = ft }, ConcreteType { Generics = []; Entity = tt } ->
                let converted = NumericConversion ft tt expression
                // no conversion in JavaScript: keep the target type for TypeScript output
                if obj.ReferenceEquals(converted, expression) then
                    Coerce(expression, fromTyp, toTyp)
                else converted
            | NullableOrNot (ConcreteType { Generics = []; Entity = ft }, fromNullable), NullableOrNot (ConcreteType { Generics = []; Entity = tt }, _) ->
                // null stays null, a value is converted
                let v = Id.New(mut = false)
                let converted = NumericConversion ft tt (Var v)
                if converted = Var v then
                    Coerce(expression, fromTyp, toTyp)
                elif fromNullable then
                    Let(v, expression, Conditional(Var v ^== Value Null, Value Null, converted))
                else
                    Let(v, expression, converted)
            | _ ->
                Coerce(expression, fromTyp, toTyp)
        elif symbol.MethodKind = MethodKind.Constructor then
            Ctor(sr.ReadNamedType symbol.ContainingType, sr.ReadConstructor symbol, [ expression ])
        else
            call symbol None [ expression ]

     member this.TransformRefExpression (x: RefExpressionData) : _ =
        x.Expression |> this.TransformExpression |> createRef

    member this.TransformQueryExpression (x: QueryExpressionData) : _ =
        let expression = x.FromClause.Expression |> this.TransformExpression
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.FromClause.Node)
        let id = Id.New symbol.Name
        env.RangeVars.Add(symbol, (id, None))
        let body = x.Body |> this.TransformQueryBody
        body (expression, Choice1Of2 symbol)

    member this.TransformQueryBody (x: QueryBodyData) : _ =
        let clauses = x.Clauses |> Seq.map this.TransformQueryClause |> List.ofSeq
        let selectOrGroup = x.SelectOrGroup |> this.TransformSelectOrGroupClause
        let continuation = x.Continuation |> Option.map this.TransformQueryContinuation
        match clauses with
        | [] -> id
        | _ -> List.reduce (>>) clauses 
        >> selectOrGroup
        >>  match continuation with
            | Some cont -> cont 
            | _ -> id

    member this.TransformQueryClause (x: QueryClauseData) : _ =
        match x with
        | QueryClauseData.FromClause    x -> this.TransformFromClause x
        | QueryClauseData.LetClause     x -> this.TransformLetClause x
        | QueryClauseData.WhereClause   x -> this.TransformWhereClause x
        | QueryClauseData.JoinClause    x -> this.TransformJoinClause x
        | QueryClauseData.OrderByClause x -> this.TransformOrderByClause x

    member this.TransformSelectOrGroupClause (x: SelectOrGroupClauseData) : _ =
        match x with
        | SelectOrGroupClauseData.SelectClause x -> this.TransformSelectClause x
        | SelectOrGroupClauseData.GroupClause  x -> this.TransformGroupClause x

    member this.TransformFromClause (x: FromClauseData) : _ =
        let querySymbol = (env.SemanticModel.GetQueryClauseInfo(x.Node).OperationInfo.Symbol :?> IMethodSymbol)
        fun (on, ri) ->
            let a, num =
                match ri with
                | Choice1Of2 ri ->
                    let a = Id.New()
                    env.RangeVars.[ri] <- (a, None) 
                    a, 2
                | Choice2Of2 (a, n, _) -> a, n + 1
            let expression = x.Expression |> this.TransformExpression
            let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
            env.RangeVars.Add(symbol, (a, Some (num - 1)))
            let b = Id.New()
            let resSelect = 
                match ri with
                | Choice1Of2 ri ->                                        
                    env.RangeVars.[ri] <- (a, Some 0) 
                    Lambda([a; b], None, NewArray [Var a; Var b])
                | _ ->
                    Lambda([a; b], None, jsConcat (Var a) [NewArray [Var b]])
            let inclSelect expr =
                match ri with
                | Choice1Of2 ri ->
                    env.RangeVars.[ri] <- (a, None)
                | _ -> ()
                env.RangeVars.[symbol] <- (b, None)
                let newResSelect = Lambda([a; b], None, this.TransformExpression expr)     
                queryCall querySymbol [on; Lambda([a], None, expression); newResSelect]      
            queryCall querySymbol [on; Lambda([a], None, expression); resSelect], Choice2Of2 (a, num, Some inclSelect)    

    member this.TransformLetClause (x: LetClauseData) : _ =
        let querySymbol = (env.SemanticModel.GetQueryClauseInfo(x.Node).OperationInfo.Symbol :?> IMethodSymbol)
        fun (on, ri) ->
            let a, num =
                match ri with
                | Choice1Of2 ri ->
                    let a = Id.New()
                    env.RangeVars.[ri] <- (a, None) 
                    a, 2
                | Choice2Of2 (a, n, _) -> a, n + 1
            let expression = x.Expression |> this.TransformExpression
            let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
            env.RangeVars.Add(symbol, (a, Some (num - 1)))
            let res = 
                match ri with
                | Choice1Of2 ri ->                                        
                    env.RangeVars.[ri] <- (a, Some 0) 
                    NewArray [Var a; expression]               
                | _ ->
                    jsConcat (Var a) [NewArray [expression]]  
            queryCall querySymbol [on; Lambda([a], None, res)], Choice2Of2 (a, num, None)    

    member this.TransformJoinClause (x: JoinClauseData) : _ =
        let querySymbol = (env.SemanticModel.GetQueryClauseInfo(x.Node).OperationInfo.Symbol :?> IMethodSymbol)
        let inExpression = x.InExpression |> this.TransformExpression
        fun (on, ri) ->
            let a, num =
                match ri with
                | Choice1Of2 ri ->
                    let a = Id.New()
                    env.RangeVars.[ri] <- (a, None) 
                    a, 2
                | Choice2Of2 (a, n, _) -> a, n + 1
            let leftExpression = x.LeftExpression |> this.TransformExpression
            let innerSymbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
            let symbol = 
                match x.Into with
                | Some into -> env.SemanticModel.GetDeclaredSymbol(into.Node)
                | _ -> innerSymbol
            let b = Id.New()
            env.RangeVars.Add(innerSymbol, (b, None))
            let rightExpression = x.RightExpression |> this.TransformExpression
            env.RangeVars.[symbol] <- (a, Some (num - 1))
            let resSelect = 
                match ri with
                | Choice1Of2 ri ->                                        
                    env.RangeVars.[ri] <- (a, Some 0) 
                    Lambda([a; b], None, NewArray [Var a; Var b])
                | _ ->
                    Lambda([a; b], None, jsConcat (Var a) [NewArray [Var b]])
            let inclSelect expr =
                match ri with
                | Choice1Of2 ri ->
                    env.RangeVars.[ri] <- (a, None)
                | _ -> ()
                env.RangeVars.[symbol] <- (b, None)
                let newResSelect = Lambda([a; b], None, this.TransformExpression expr)     
                queryCall querySymbol [on; inExpression; Lambda([a], None, leftExpression); Lambda([b], None, rightExpression); newResSelect]
            queryCall querySymbol [on; inExpression; Lambda([a], None, leftExpression); Lambda([b], None, rightExpression); resSelect], Choice2Of2 (a, num, Some inclSelect)
    
    member this.TransformWhereClause (x: WhereClauseData) : _ =
        let querySymbol = (env.SemanticModel.GetQueryClauseInfo(x.Node).OperationInfo.Symbol :?> IMethodSymbol)
        fun (on, ri) ->
            let expression = x.Condition |> this.TransformExpression
            let a, ri =
                match ri with
                | Choice1Of2 ri -> fst env.RangeVars.[ri], Choice1Of2 ri
                | Choice2Of2 (a, n, _) -> a, Choice2Of2 (a, n, None)
            queryCall querySymbol [on; Lambda([a], None, expression)], ri

    member this.TransformOrderByClause (x: OrderByClauseData) : _ =
        let orderings = x.Orderings |> Seq.map this.TransformOrdering |> List.ofSeq
        List.reduce (>>) orderings

    member this.TransformOrdering (x: OrderingData) : _ =
        let querySymbol = (env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol)
        fun (on, ri) ->
            let expression = x.Expression |> this.TransformExpression
            let a, ri =
                match ri with
                | Choice1Of2 ri -> fst env.RangeVars.[ri], Choice1Of2 ri
                | Choice2Of2 (a, n, _) -> a, Choice2Of2 (a, n, None)
            queryCall querySymbol [on; Lambda([a], None, expression)], ri

    member this.TransformSelectClause (x: SelectClauseData) : _ =
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        fun (on, ri) ->
            match ri with
            | Choice2Of2 (_, _, Some cont) ->
                cont x.Expression
            | _ ->
            let a =
                match ri with
                | Choice1Of2 ri -> fst env.RangeVars.[ri]
                | Choice2Of2 (a, _, _) -> a
            let expression = x.Expression |> this.TransformExpression
            if symbol = null then
                match IgnoreExprSourcePos expression with
                | Var v when v = a -> on
                | _ -> failwith "invalid query form at select clause"
            else
                queryCall symbol [on; Lambda([a], None, expression)]

    member this.TransformGroupClause (x: GroupClauseData) : _ =
        let symbol = env.SemanticModel.GetSymbolInfo(x.Node).Symbol :?> IMethodSymbol
        fun (on, ri) ->
            let groupExpression = x.GroupExpression |> this.TransformExpression
            let byExpression = x.ByExpression |> this.TransformExpression
            let a =
                match ri with
                | Choice1Of2 ri -> fst env.RangeVars.[ri]
                | Choice2Of2 (a, _, _) -> a
            queryCall symbol [on; Lambda([a], None, byExpression); Lambda([a], None, groupExpression)]

    member this.TransformQueryContinuation (x: QueryContinuationData) : _ =
        let symbol = env.SemanticModel.GetDeclaredSymbol(x.Node)
        let id = Id.New symbol.Name
        env.RangeVars.Add(symbol, (id, None))
        let body = x.Body |> this.TransformQueryBody
        fun expr -> body (expr, Choice1Of2 symbol)

    member this.TransformInterpolatedStringExpression (x: InterpolatedStringExpressionData) : _ =
        // each part is a string, or a number that JavaScript `+` converts like .NET does once the chain
        // has started with a string: start with "" when the first part isn't one, so `$"{a}{b}"` doesn't add
        match x.Contents |> Seq.map this.TransformInterpolatedStringContent |> List.ofSeq with
        | [] -> Value (String "")
        | ((_, isString) :: _) as parts ->
            let parts = if isString then parts else (Value (String ""), true) :: parts
            parts |> List.map fst |> List.reduce (^+)

    /// An interpolation hole's value as .NET's string conversion gives it (no format string):
    /// the expression and whether it is already a string (otherwise a number, which `+` converts correctly).
    member this.InterpolationHoleToString (expr: Expression, t: ITypeSymbol) : Expression * bool =
        if isNull t then Macros.formatValue expr "", true else
        match t.SpecialType with
        | SpecialType.System_String ->
            match IgnoreExprSourcePos expr with
            | Value (String _) -> expr, true
            | _ -> Binary(expr, BinaryOperator.``??``, Value (String "")), true
        | SpecialType.System_Char -> expr, true
        | SpecialType.System_Boolean -> Conditional(expr, Value (String "True"), Value (String "False")), true
        | SpecialType.System_SByte | SpecialType.System_Byte | SpecialType.System_Int16 | SpecialType.System_UInt16
        | SpecialType.System_Int32 | SpecialType.System_UInt32 | SpecialType.System_Int64 | SpecialType.System_UInt64 ->
            expr, false
        | SpecialType.System_Nullable_T ->
            match t with
            | :? INamedTypeSymbol as nt when nt.TypeArguments.Length = 1 ->
                let v = Id.New(mut = false)
                let inner, _ = this.InterpolationHoleToString(Var v, nt.TypeArguments[0])
                Let(v, expr, Conditional(Var v ^== Value Null, Value (String ""), inner)), true
            | _ -> Macros.formatValue expr "", true
        | _ when t.TypeKind = TypeKind.Enum -> this.EnumToString(t, expr), true
        | _ ->
        match this.KnownToString(t, expr) with
        | Some s -> s, true
        | None ->
            // objects, structs, interfaces, type parameters, double/float/decimal: null is "",
            // .NET number format, otherwise the value's JavaScript toString (ToString overrides)
            Macros.formatValue expr "", true

    member this.TransformDeclarationPattern (x: DeclarationPatternData) : (Id -> Expression) =
        let typ = env.SemanticModel.GetTypeInfo(x.Type.Node).Type |> sr.ReadType
        let designation = x.Designation |> this.TransformVariableDesignation
        let rTyp = env.SemanticModel.GetTypeInfo(x.Designation.Node).Type
        fun v -> 
            let c = Id.New("$c", mut = false)
            Let (c, 
                TypeCheck(Var v, typ) |> withExprSourcePos x.Node, 
                Conditional(
                    Var c, 
                    Sequential [ this.PatternSet(designation, Var v, Some rTyp); Value (Bool true) ],
                    Value (Bool false)
                )
            )

    member this.TransformConstantPattern (x: ConstantPatternData) : (Id -> Expression) =
        match decimalConstantOpt x.Expression.Node with
        | Some c -> fun v -> Macros.UncheckedEquals (Var v) c
        | None ->
        match getConstantValueOfExpressionOpt x.Expression.Node with
        | Some c ->
            fun v -> Var v ^== c
        | None ->
            let typ = env.SemanticModel.GetTypeInfo(x.Expression.Node).Type |> sr.ReadType
            fun v -> TypeCheck (Var v, typ)

    member this.TransformDiscardPattern (x: DiscardPatternData) : _ =
        fun _ -> Value (Bool true)

    member this.TransformVarPattern (x: VarPatternData) : _ =
        let designation = x.Designation |> this.TransformVariableDesignation
        match x.Designation with
        | VariableDesignationData.ParenthesizedVariableDesignation _ ->
            // var (a, b): deconstructs the value, which also has to be non-null
            let inputType, info =
                // the pattern operation is found from the closest ancestor that has an operation
                let rec closestOperation (n: SyntaxNode) =
                    if isNull n then null else
                    match env.SemanticModel.GetOperation(n) with
                    | null -> closestOperation n.Parent
                    | op -> op
                match closestOperation x.Node with
                | null -> null, None
                | op ->
                    op.DescendantsAndSelf() |> Seq.tryPick (function
                        // Roslyn gives the recursive pattern the syntax of the parenthesized designation
                        | :? IPatternOperation as p when (p.Syntax = (x.Node :> SyntaxNode) || p.Syntax.Parent = (x.Node :> SyntaxNode)) && not (isNull p.InputType) ->
                            Some (p.InputType, Deconstruction.OfPattern p)
                        | _ -> None
                    )
                    |> Option.defaultWith (fun () -> env.SemanticModel.GetTypeInfo(x.Node).Type, None)
            if not (inputType :? INamedTypeSymbol) then
                fun v ->
                    Sequential [ this.PatternSet(designation, Var v, None); Value (Bool true) ]
            else
                fun v ->
                    let set = Sequential [ this.PatternSet(designation, Var v, Some inputType, ?info = info); Value (Bool true) ]
                    if inputType.IsReferenceType then (Var v ^!= Value Null) ^&& set else set
        | _ ->
        fun v ->
            Sequential [ this.PatternSet(designation, Var v, None); Value (Bool true) ]

    member this.TransformRecursivePattern (x: RecursivePatternData) : _ =
        let positionalPatternClause = x.PositionalPatternClause |> Option.map this.TransformPositionalPatternClause
        let propertyPatternClause = x.PropertyPatternClause |> Option.map this.TransformPropertyPatternClause
        let designation = x.Designation |> Option.map this.TransformVariableDesignation
        let typ = x.Type |> Option.map (fun t -> env.SemanticModel.GetTypeInfo(t.Node).Type |> sr.ReadType)
        fun v ->
            let condition =
                match typ with
                | Some typ -> TypeCheck(Var v, typ) |> withExprSourcePos x.Node
                | None -> Var v ^!= Value Null
            let matches =
                [ positionalPatternClause; propertyPatternClause ] |> List.choose id
                |> List.fold (fun result pattern -> result ^&& pattern v) condition
            match designation with
            | Some d ->
                let operation = env.SemanticModel.GetOperation(x.Node) :?> IRecursivePatternOperation
                matches ^&& Sequential [ this.PatternSet(d, Var v, Some operation.NarrowedType); Value (Bool true) ]
            | None -> matches

    member this.TransformPositionalPatternClause (x: PositionalPatternClauseData) : _ =
        let subpatterns = x.Subpatterns |> Seq.map this.TransformSubpattern |> List.ofSeq
        let len = List.length subpatterns
        let vars = List.init len (fun _ -> Id.New())
        let operation = env.SemanticModel.GetOperation(x.Node.Parent) :?> IRecursivePatternOperation
        let deconstruct = operation.DeconstructSymbol :?> IMethodSymbol
        fun v ->
            Sequential [
                if isNull deconstruct then
                    yield! vars |> List.mapi (fun i tv -> NewVar(tv, ItemGet(Var v, Value (Int i), Pure)))
                else
                    yield! vars |> List.map (fun tv -> NewVar(tv, Undefined))
                    yield call deconstruct (Some (Var v)) (vars |> List.map (Var >> createRef))
                yield (
                    (subpatterns, vars) ||> List.map2 (fun p tv -> p tv) |> List.fold (^&&) (Value (Bool true))
                )
            ]

    member this.TransformPropertyPatternClause (x: PropertyPatternClauseData) : _ =
        let subpatterns = x.Subpatterns |> Seq.map this.TransformSubpattern |> List.ofSeq
        fun v ->
            subpatterns 
            |> List.map (fun p -> p v)
            |> List.fold (^&&) (Value (Bool true))

    member this.TransformSubpattern (x: SubpatternData) : _ =
        let pattern = x.Pattern |> this.TransformPattern
        match x.ExpressionColon with
        | None -> pattern
        | Some (BaseExpressionColonData.NameColon nc) ->
            let symbol = env.SemanticModel.GetSymbolInfo(nc.Name.Node).Symbol
            let id = Id.New(mut = false)
            if symbol.ContainingType.IsAnonymousType then
                fun v ->
                    Let (id, ItemGet(Var v, Value (String (symbol.Name)), NoSideEffect), pattern id)
            else
                match symbol with
                | :? IPropertySymbol as propSymbol ->
                    fun v ->
                        Let (id, call (getMethodOf propSymbol) (Some (Var v)) [], pattern id)
                            // TODO property indexers
                | :? IFieldSymbol as fieldSymbol ->
                    let typ = sr.ReadNamedType symbol.ContainingType
                    fun v ->
                        Let (id, FieldGet(Some (Var v), typ, fieldSymbol.Name), pattern id)
                | _ ->
                    failwith "Expecting field or property in recursive pattern"
        | Some (BaseExpressionColonData.ExpressionColon ec) ->
            let rec getSymbols (e: ExpressionData) acc =
                match e with
                | ExpressionData.MemberAccessExpression ma ->
                    let symbol = env.SemanticModel.GetSymbolInfo(ma.Name.Node).Symbol
                    getSymbols ma.Expression (symbol :: acc)
                | _ ->
                    let symbol = env.SemanticModel.GetSymbolInfo(e.Node).Symbol
                    symbol :: acc
            let symbols = getSymbols ec.Expression []
            fun v ->
                let value =
                    (Var v, symbols)
                    ||> List.fold (fun e symbol ->
                        if symbol.ContainingType.IsAnonymousType then
                            ItemGet(e, Value (String (symbol.Name)), NoSideEffect)
                        else
                            match symbol with
                            | :? IPropertySymbol as propSymbol ->
                                call (getMethodOf propSymbol) (Some e) []
                            | :? IFieldSymbol as fieldSymbol ->
                                let typ = sr.ReadNamedType symbol.ContainingType
                                FieldGet(Some e, typ, fieldSymbol.Name)
                            | _ ->
                                failwith "Expecting field or property in recursive pattern"
                    )
                let id = Id.New(mut = false)
                Let (id, value, pattern id)

    member this.TransformParenthesizedPattern (x: ParenthesizedPatternData) : _ =
        x.Pattern |> this.TransformPattern

    member this.TransformRelationalPattern (x: RelationalPatternData) : _ =
        let op =
            match x.OperatorToken with
            | RelationalPatternOperatorToken.EqualsEqualsToken      -> BinaryOperator.EqualsOp    
            | RelationalPatternOperatorToken.ExclamationEqualsToken -> BinaryOperator.NotEquals
            | RelationalPatternOperatorToken.LessThanToken          -> BinaryOperator.Less
            | RelationalPatternOperatorToken.LessThanEqualsToken    -> BinaryOperator.LessOrEquals
            | RelationalPatternOperatorToken.GreaterThanToken       -> BinaryOperator.Greater
            | RelationalPatternOperatorToken.GreaterThanEqualsToken -> BinaryOperator.GreaterOrEquals
        match decimalConstantOpt x.Expression.Node with
        | Some c ->
            let isDecimalInput =
                match env.SemanticModel.GetOperation(x.Node) with
                | :? IPatternOperation as p -> p.InputType.SpecialType = SpecialType.System_Decimal
                | _ -> false
            fun v ->
                let res = Binary(Macros.UncheckedCompare (Var v) c, op, Value (Int 0))
                if isDecimalInput then res else
                // null and values of other types do not match
                (Var v ^!= Value Null) ^&& (Unary(UnaryOperator.typeof, Var v) ^=== Value (String "object")) ^&& res
        | None ->
        let expression = x.Expression |> this.TransformExpression
        fun v -> Binary(Var v, op, expression)

    member this.TransformTypePattern (x: TypePatternData) : _ =
        let typ = env.SemanticModel.GetTypeInfo(x.Type.Node).Type |> sr.ReadType
        fun v -> TypeCheck (Var v, typ) |> withExprSourcePos x.Node

    member this.TransformBinaryPattern (x: BinaryPatternData) : _ =
        let left = x.Left |> this.TransformPattern
        let right = x.Right |> this.TransformPattern
        match x.Kind with
        | BinaryPatternKind.OrPattern -> 
            fun v -> left v ^|| right v
        | BinaryPatternKind.AndPattern -> 
            fun v -> left v ^&& right v

    member this.TransformUnaryPattern (x: UnaryPatternData) : _ =
        let pattern = x.Pattern |> this.TransformPattern
        fun v -> Unary(UnaryOperator.``!``, pattern v)

    member this.TransformListPattern (x: ListPatternData) : _ =
        let patterns = x.Patterns |> Seq.map this.TransformPattern |> List.ofSeq
        let designation = x.Designation |> Option.map this.TransformVariableDesignation
        let typ = env.SemanticModel.GetTypeInfo(x.Node).ConvertedType
        
        let getItem =
            // arrays, and strings (their indexer is Chars, not Item)
            if typ.TypeKind = TypeKind.Array || typ.SpecialType = SpecialType.System_String then
                fun v i ->
                    ItemGet(Var v, i, Pure)
            else
                let itemMeth = 
                    match typ.GetMembers("get_Item").OfType<IMethodSymbol>() |> Seq.tryHead with
                    | Some m -> m |> sr.ReadMethod
                    | None -> failwith "List patterns are only supported for types defining Item property"
                let td = typ |> sr.ReadType
                fun v i ->
                    Call (Some (Var v), NonGeneric td.TypeDefinition, NonGeneric itemMeth, [ i ])
        
        fun v ->
            let length = List.length patterns
            let sliceIdx = x.Patterns |> Seq.tryFindIndex (function PatternData.SlicePattern _ -> true | _ -> false)
            match sliceIdx with
            | None ->
                List.reduce (^&&) [
                    Call(None, NonGeneric Definitions.SeqModule, NonGeneric Definitions.SeqLength, [ Var v ]) ^== (Value (Int length))
                    for i, p in Seq.indexed patterns do
                        let e = Id.New(mut = false)
                        Let (e, getItem v (Value (Int i)), p e)
                ]
            | Some sliceIdx ->
                let l = Id.New("_l", mut = false)
                Let (l, Call(None, NonGeneric Definitions.SeqModule, NonGeneric Definitions.SeqLength, [ Var v ]),
                    List.reduce (^&&) [
                        yield Var l ^>= (Value (Int (length - 1)))
                        for i, p in Seq.indexed patterns do
                            let e = Id.New(mut = false)
                            if i < sliceIdx then
                                yield Let (e, getItem v (Value (Int i)), p e)
                            elif i > sliceIdx then
                                yield Let (e, getItem v (Var l ^- (Value (Int (length - i)))), p e)
                            else
                                // `.. pattern`: the sub-pattern on the elements between the fixed ones
                                match x.Patterns |> Seq.item sliceIdx with
                                | PatternData.SlicePattern sp when sp.Pattern.IsSome ->
                                    if not (typ.TypeKind = TypeKind.Array || typ.SpecialType = SpecialType.System_String) then
                                        err sp.Node "A slice pattern with a sub-pattern is only supported on arrays and strings in JavaScript translation"
                                    let slice =
                                        Appl(ItemGet(Var v, Value (String "slice"), Pure),
                                            [ Value (Int sliceIdx); Var l ^- Value (Int (length - 1 - sliceIdx)) ], Pure, None)
                                    yield Let (e, slice, p e)
                                | _ -> ()
                    ]
                )

    member this.TransformSlicePattern (x: SlicePatternData) : _ =
        // `..` matches any elements; a `.. pattern` sub-pattern is applied by TransformListPattern
        match x.Pattern with
        | Some p -> this.TransformPattern p
        | None -> fun _ -> Value (Bool true)

    member this.TransformPatternOnValue (x: PatternData) (next: Id -> Expression) : Id -> Expression =
        match x with
        | PatternData.BinaryPattern p when p.Kind = BinaryPatternKind.AndPattern ->
            this.TransformPatternOnValue p.Left (this.TransformPatternOnValue p.Right next)
        | PatternData.ParenthesizedPattern p -> this.TransformPatternOnValue p.Pattern next
        | _ ->
        let pattern =
            this.TransformRawPattern x
        let operation = env.SemanticModel.GetOperation(x.Node) :?> IPatternOperation
        let unwrap =
            match x with
            | PatternData.ConstantPattern _
            | PatternData.RelationalPattern _ -> true
            | PatternData.DeclarationPattern _
            | PatternData.TypePattern _
            | PatternData.RecursivePattern _ ->
                not (SymbolEqualityComparer.Default.Equals(operation.InputType, operation.NarrowedType))
            | _ -> false
        match if unwrap then tryGetUnionValueProperty operation.InputType else None with
        | Some (valueProperty, nullable) ->
            let isNullPattern =
                match x with
                | PatternData.ConstantPattern p ->
                    match getConstantValueOfExpressionOpt p.Expression.Node with
                    | Some (Value Null) -> true
                    | _ -> false
                | _ -> false
            let pattern =
                match x with
                | PatternData.ConstantPattern _
                | PatternData.RelationalPattern _ when not isNullPattern ->
                    let typ = sr.ReadType operation.NarrowedType
                    fun value -> (TypeCheck(Var value, typ) |> withExprSourcePos x.Node) ^&& pattern value
                | _ -> pattern
            fun v ->
                let value = Id.New(mut = false)
                let afterMatch = if isNullPattern then next v else next value
                let matched =
                    Let(value, call (getMethodOf valueProperty) (Some (Var v)) [], pattern value ^&& afterMatch)
                if nullable then
                    if isNullPattern then Conditional(Var v ^== Value Null, next v, matched)
                    else (Var v ^!= Value Null) ^&& matched
                else matched
        | None ->
            fun v -> pattern v ^&& next v

    member this.TransformPattern (x: PatternData) : Id -> Expression =
        this.TransformPatternOnValue x (fun _ -> Value (Bool true))

    member this.TransformRawPattern (x: PatternData) : Id -> Expression =
        match x with
        | PatternData.DiscardPattern       x -> this.TransformDiscardPattern x
        | PatternData.DeclarationPattern   x -> this.TransformDeclarationPattern x
        | PatternData.VarPattern           x -> this.TransformVarPattern x
        | PatternData.RecursivePattern     x -> this.TransformRecursivePattern x
        | PatternData.ConstantPattern      x -> this.TransformConstantPattern x
        | PatternData.ParenthesizedPattern x -> this.TransformParenthesizedPattern x
        | PatternData.RelationalPattern    x -> this.TransformRelationalPattern x
        | PatternData.TypePattern          x -> this.TransformTypePattern x
        | PatternData.BinaryPattern        x -> this.TransformBinaryPattern x
        | PatternData.UnaryPattern         x -> this.TransformUnaryPattern x
        | PatternData.ListPattern          x -> this.TransformListPattern x
        | PatternData.SlicePattern         x -> this.TransformSlicePattern x

    member this.TransformIsPatternExpression (x: IsPatternExpressionData) : _ =
        let expression = x.Expression |> this.TransformExpression
        let pattern = x.Pattern |> this.TransformPattern
        let i = Id.New("$i", mut = false)
        Let (i, expression, pattern i)

    member this.TransformInterpolatedStringContent (x: InterpolatedStringContentData) : Expression * bool =
        match x with
        | InterpolatedStringContentData.InterpolatedStringText x -> 
            Value (String x.Node.TextToken.ValueText), true
        | InterpolatedStringContentData.Interpolation x -> 
            let align =
                x.AlignmentClause |> Option.map (fun a ->
                    match getConstantValueOfExpression a.Value.Node with
                    | Value v -> "," + v.Value.ToString()
                    | _ -> failwith "Decimal not supported for string alignment"
                )
            let expr = x.Expression |> this.TransformExpression
            // types whose ToString(string) proxy implements .NET format strings
            let formatted =
                match x.FormatClause, env.SemanticModel.GetTypeInfo(x.Expression.Node).Type with
                | Some f, (:? INamedTypeSymbol as t) when t.ContainingNamespace.ToDisplayString() = "System" && (t.Name = "DateTime" || t.Name = "DateOnly" || t.Name = "TimeOnly" || t.Name = "TimeSpan" || t.Name = "Guid") ->
                    t.GetMembers("ToString") |> Seq.tryPick (function
                        | :? IMethodSymbol as m when not m.IsStatic && m.Parameters.Length = 1 && m.Parameters[0].Type.SpecialType = SpecialType.System_String ->
                            Some (call m (Some expr) [ Value (String f.Node.FormatStringToken.ValueText) ])
                        | _ -> None
                    )
                | _ -> None
            let aligned a s =
                Call(None, NonGeneric Definitions.String, NonGeneric Definitions.StringFormat1, [ Value (String ("{0" + a + "}")); s ])
            match formatted, align, x.FormatClause with
            | Some s, None, _ -> s, true
            | Some s, Some a, _ -> aligned a s, true
            | None, _, Some f ->
                let s = Macros.formatValue expr f.Node.FormatStringToken.ValueText
                (match align with Some a -> aligned a s | None -> s), true
            | None, Some a, None ->
                let s, _ = this.InterpolationHoleToString(expr, env.SemanticModel.GetTypeInfo(x.Expression.Node).Type)
                aligned a s, true
            | None, None, None ->
                this.InterpolationHoleToString(expr, env.SemanticModel.GetTypeInfo(x.Expression.Node).Type)

    member this.TransformCheckedStatement (x: CheckedStatementData) : _ =
        this.TransformBlock x.Block

    member this.TransformCheckedExpression (x: CheckedExpressionData) : _ =
        this.TransformExpression x.Expression

    member this.TransformRangeExpression (x: RangeExpressionData) : _ =
        // a..b, a missing start is 0, a missing end is ^0
        let operand fromEnd o =
            match o with
            | Some o -> this.TransformExpression o
            | None -> this.NewIndex(Value (Int 0), fromEnd)
        let t = this.IndexOrRangeType "Range"
        let ctor = t.InstanceConstructors |> Seq.find (fun c -> c.Parameters.Length = 2)
        Ctor(sr.ReadNamedType t, sr.ReadConstructor ctor, [ operand false x.LeftOperand; operand true x.RightOperand ])

    member this.TransformSwitchExpression (x: SwitchExpressionData) : _ =
        let governingExpression = x.GoverningExpression |> this.TransformExpression
        let arms = x.Arms |> Seq.map this.TransformSwitchExpressionArm |> List.ofSeq
        let res = Id.New(mut = false)
        let sv = Id.New("$sv", mut = false)
        Let (sv, governingExpression, 
            // .NET throws SwitchExpressionException, an InvalidOperationException
            let invalidOp =
                Ctor(
                    NonGeneric (TypeDefinition { Assembly = "netstandard"; FullName = "System.InvalidOperationException" }),
                    Constructor { CtorParameters = [ NonGenericType Definitions.String ] },
                    [ Value (String "Non-exhaustive switch expression failed to match its input.") ])
            let unmatched = StatementExpr(Throw invalidOp, None) 
            (arms, unmatched) 
            ||> List.foldBack (fun (pattern, body) rest ->
                Conditional (pattern sv, body, rest)
            )
        )

    member this.TransformSwitchExpressionArm (x: SwitchExpressionArmData) : _ =
        let pattern = x.Pattern |> this.TransformPattern
        let whenClause = x.WhenClause |> Option.map this.TransformWhenClause
        let expression = x.Expression |> this.TransformExpression
        let patternWithWhen =
            fun id ->
                match whenClause, pattern id with
                | Some we, Value (Bool true) -> we
                | Some we, pt -> pt ^&& we  
                | None, pt -> pt
        patternWithWhen, expression

    member this.TransformWithExpression (x: WithExpressionData) : _ =
        let expression = x.Expression |> this.TransformExpression
        let o = Id.New()
        let initializer = x.Initializer |> RoslynTransformer(env.WithInitializing(o)).TransformInitializerExpression
        let t = env.SemanticModel.GetTypeInfo(x.Expression.Node).Type
        let copy = if isMutableStruct t then this.CopyStruct(t, expression) else JSRuntime.Clone(expression)
        Let(o, copy, Sequential [initializer; Var o])

    member this.TransformExpressionElement (x: ExpressionElementData) : _ =
        let expression = x.Expression |> this.TransformExpression |> this.CopyIfMutableStruct x.Expression.Node
        expression, false

    member this.TransformSpreadElement (x: SpreadElementData) : _ =
        let expression = x.Expression |> this.TransformExpression
        expression, true

    member this.TransformCollectionElement (x: CollectionElementData) : _ =
        match x with
        | CollectionElementData.ExpressionElement x -> this.TransformExpressionElement x
        | CollectionElementData.SpreadElement     x -> this.TransformSpreadElement x
        | CollectionElementData.WithElement      _ -> failwith "Collection arguments must be read with the collection expression"

    member this.TransformCollectionExpression (x: CollectionExpressionData) : _ =
        let elements =
            x.Elements |> Seq.choose (function
                | CollectionElementData.WithElement _ -> None
                | e -> Some (this.TransformCollectionElement e)) |> List.ofSeq
        let operation = env.SemanticModel.GetOperation(x.Node) :?> ICollectionExpressionOperation
        let iocType = env.SemanticModel.GetTypeInfo(x.Node).ConvertedType
        // the value of an IList<T> or ICollection<T> is a List<T>
        let iocType, constructMethod =
            match iocType.OriginalDefinition.SpecialType with
            | SpecialType.System_Collections_Generic_IList_T
            | SpecialType.System_Collections_Generic_ICollection_T ->
                let list = env.SemanticModel.Compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")
                let list = list.Construct((iocType :?> INamedTypeSymbol).TypeArguments[0])
                list :> ITypeSymbol, list.InstanceConstructors |> Seq.find (fun c -> c.Parameters.Length = 0)
            | _ -> iocType, operation.ConstructMethod
        // for the read-only interfaces and spans it is an array
        let isArrayInterface =
            match iocType.OriginalDefinition.SpecialType with
            | SpecialType.System_Collections_Generic_IEnumerable_T
            | SpecialType.System_Collections_Generic_IReadOnlyCollection_T
            | SpecialType.System_Collections_Generic_IReadOnlyList_T -> true
            | _ ->
                match iocType with
                | :? INamedTypeSymbol as nt when nt.TypeArguments.Length = 1 -> (sr.ReadNamedType nt).Entity = Definitions.ReadOnlySpanType
                | _ -> false
        let bindings = ResizeArray<Id * Expression>()
        let arguments =
            operation.ConstructArguments |> Seq.map (fun argument ->
                let argument = argument :?> IArgumentOperation
                let value = argument.Value
                let expression =
                    if value.Kind = OperationKind.CollectionExpressionElementsPlaceholder then None else
                    let id = Id.New(mut = false)
                    bindings.Add(id, this.TransformBoundArgumentValue value)
                    Some (Var id)
                argument.Parameter.Ordinal, expression
            ) |> Map.ofSeq
        let getArguments items =
            constructMethod.Parameters |> Seq.map (fun p ->
                match arguments[p.Ordinal] with
                | Some e -> e
                | None -> items
            ) |> List.ofSeq
        
        let coll = Id.New(mut = false)          
        let c = Id.New(mut = false)

        let arrayItems() =
            Let(coll, NewArray [], Sequential [
                for element, isSpread in elements do
                    if isSpread then
                        yield Call(None, NonGeneric Definitions.SeqModule, NonGeneric Definitions.SeqIter,
                            [ Lambda([c], None, ApplAny(ItemGet(Var coll, Value (String "push"), Pure), [ Var c ])); element ])
                    else
                        yield ApplAny(ItemGet(Var coll, Value (String "push"), Pure), [ element ])
                yield Var coll
            ])

        let iocTypOpt =
            match iocType with
            | :? INamedTypeSymbol as nt -> Some (sr.ReadNamedType nt)
            | _ -> None

        // build it as T[], then coerce to the target type
        let arrayAsInterface =
            match iocType, iocTypOpt with
            | (:? INamedTypeSymbol as nt), Some t when isArrayInterface ->
                Some (ArrayType (sr.ReadType nt.TypeArguments[0], 1), ConcreteType t)
            | _ -> None
        let coll =
            match arrayAsInterface with
            | Some (arrTyp, _) -> Id.New(mut = false, typ = arrTyp)
            | None -> coll
        // the items of spread elements
        let c =
            match arrayAsInterface, iocType with
            | Some (ArrayType (t, _), _), _ -> Id.New(mut = false, typ = t)
            | _, (:? IArrayTypeSymbol as at) -> Id.New(mut = false, typ = sr.ReadType at.ElementType)
            | _, (:? INamedTypeSymbol as nt) ->
                // the element type of a collection type: the T of its IEnumerable<T>
                let elemTyp =
                    Seq.append [ nt ] nt.AllInterfaces
                    |> Seq.tryPick (fun i ->
                        if i.IsGenericType && i.ConstructedFrom.SpecialType = SpecialType.System_Collections_Generic_IEnumerable_T then
                            Some i.TypeArguments[0]
                        else None
                    )
                match elemTyp with
                | Some t -> Id.New(mut = false, typ = sr.ReadType t)
                | None -> c
            | _ -> c

        let emptyColl, addItem, make =
            if iocType.TypeKind = TypeKind.Array || isArrayInterface then
                NewArray [],
                (fun item -> ApplAny(ItemGet(Var coll, Value (String "push"), Pure), [ item ])),
                None
            else
                if not (isNull constructMethod) && constructMethod.MethodKind <> MethodKind.Constructor then
                    Undefined,
                    (fun _ -> Undefined),
                    Some (fun () -> call constructMethod None (getArguments (arrayItems())))
                else
                    let addSymbol = 
                        let addMethods = iocType.GetMembers("Add").OfType<IMethodSymbol>() |> Array.ofSeq
                        match addMethods.Length with
                        | 1 ->
                            addMethods[0]
                        | 0 ->
                            failwith $"Add method not found for collection initializer on type {iocType.ToDisplayString()}"
                        | _ ->
                            failwith $"Collection initializer is only supported with a non-overloaded Add method on type {iocType.ToDisplayString()}"
                    let addM = addSymbol |> sr.ReadGenericMethod
                    Ctor(iocTypOpt.Value, sr.ReadConstructor constructMethod, getArguments Undefined),
                    (fun item -> Call(Some (Var coll), iocTypOpt.Value, addM, [ item ])),
                    None

        let result =
            match make with
            | Some make -> make()
            | None ->
                Let(coll, emptyColl,
                    Sequential [
                        for (e, isSpread) in elements do
                            if isSpread then
                                Call(None, NonGeneric Definitions.SeqModule, NonGeneric Definitions.SeqIter,
                                    [ Lambda([c], None, addItem (Var c)); e ])
                            else
                                addItem e
                        match arrayAsInterface with
                        | Some (arrTyp, iTyp) -> Coerce(Var coll, arrTyp, iTyp)
                        | None -> Var coll
                    ]
                )
        List.foldBack (fun (v, e) body -> Let(v, e, body)) (List.ofSeq bindings) result

    member this.TransformFieldExpression (x: FieldExpressionData) : _ =
        let f = env.BackingField.Value
        let target =
            if f.IsStatic then None else
            match env.Initializing with
            | Some i -> Var i
            | _ -> Var env.This.Value
            |> Some
        FieldGet(target, sr.ReadNamedType f.ContainingType, f.Name)

open System.Linq

let rec private isWebControlType (sr: SymbolReader) (c: INamedTypeSymbol) =
    let typ = sr.ReadNamedTypeDefinition c
    match typ.Value.FullName with
    | "WebSharper.Web.FSharpInlineControl"
    | "WebSharper.Web.InlineControl" ->
        false
    | _ ->
        match c.BaseType with
        | null -> false
        | bCls ->
            let bTyp = sr.ReadNamedTypeDefinition bCls
            bTyp.Value.FullName = "WebSharper.Web.Control" || isWebControlType sr bCls

let contentType =
    TypeDefinition {
        Assembly = "WebSharper.Sitelets"
        FullName = "WebSharper.Sitelets.Content"
    }

let uiContentType =
    TypeDefinition {
        Assembly = "WebSharper.UI"
        FullName = "WebSharper.UI.Server.Content"
    }

// Searches for calls within server-side code to method with JavaScript-enabled parameters.
let scanExpression (env: Environment) (node: SyntaxNode) =

    let getBundleMethod (typ: TypeDefinition, m: Method, arguments: SeparatedSyntaxList<ArgumentSyntax>) =
        if typ = contentType && (m.Value.MethodName = "Bundle" || m.Value.MethodName = "BundleScope") then
            match env.SemanticModel.GetConstantValue(arguments[0].Expression).Value with
            | :? string as value when value <> null ->
                Ok [ value ]
            | _ ->
                Error $"Content.{m.Value.MethodName}'s Bundle argument must be constant string"   
        elif typ = contentType && (m.Value.MethodName = "BundleScopes") then
            match env.SemanticModel.GetConstantValue(arguments[0].Expression).Value with
            | :? (string[]) as values when values <> null ->
                Ok (List.ofArray values)
            | _ ->
                Error "Content.BundleScopes' Bundles argument must be constant array of strings"   
        elif (typ = contentType || typ = uiContentType) && m.Value.MethodName.StartsWith "Page" then
            let bundleArgument =
                arguments |> Seq.tryFind (fun a -> 
                    a.NameColon |> Option.ofObj |> Option.exists (fun nc ->
                        match env.SemanticModel.GetSymbolInfo(nc.Name).Symbol with
                        | :? IParameterSymbol as symbol -> symbol.Name = "Bundle"
                        | _ -> false
                    )
                )
            match bundleArgument with 
            | Some ba -> 
                match env.SemanticModel.GetConstantValue(ba.Expression).Value with
                | :? string as value when value <> null ->
                    Ok [ value ]
                | _ ->
                    Error $"Content.Page's Bundle argument must be constant string"   
            | _ ->
                Ok []
        else
            Ok []

    let getTypeAndMethod (symbol: IMethodSymbol) =
        let symbol =
            match symbol.OverriddenMethod with
            | null -> symbol
            | symbol -> symbol
        let eSymbol =
            match symbol.ReducedFrom with
            | null -> symbol
            | symbol -> symbol
        let typ = env.SymbolReader.ReadNamedType eSymbol.ContainingType
        let ma = 
            (symbol.TypeArguments, eSymbol.TypeParameters) 
            ||> Seq.map2 (fun a p -> if a.Equals p then dynTyp else env.SymbolReader.ReadType a) 
            |> List.ofSeq
        let meth = Generic (env.SymbolReader.ReadMethod eSymbol) ma
        typ.Entity, meth.Entity

    /// The type of the values passed to a parameter, the items of a `params` array can be passed separately
    let argumentTypes (p: IParameterSymbol) =
        match env.SymbolReader.ReadType p.Type with
        | ArrayType (t, 1) as a when p.IsParams -> [ a; t ]
        | t -> [ t ]

    let rec scan bundleScope (node: SyntaxNode) =

        let default'() =
            Seq.iter (scan bundleScope) (node.ChildNodes())

        let checkQuotedArgs indexes (args: ArgumentListSyntax) =
            args.Arguments |> Seq.iteri (fun i a -> 
                if indexes |> Array.contains i then
                    match a.Expression with
                    | :? LambdaExpressionSyntax as e ->
                        match e.Body with
                        | :? InvocationExpressionSyntax as e ->
                            let esymbol = env.SemanticModel.GetSymbolInfo(e).Symbol :?> IMethodSymbol
                            if not (isNull esymbol) then
                                let etyp, emeth = getTypeAndMethod esymbol
                                env.Compilation.AddQuotedMethod(etyp, emeth, bundleScope)
                            let pos = getSourcePos e
                            let argTypes = esymbol.Parameters |> Seq.collect argumentTypes
                            for t in argTypes do
                                if t.CanHaveDeserializer then
                                    env.Compilation.AddTypeNeedingDeserialization(t, pos, bundleScope)
                        | :? IdentifierNameSyntax as e ->
                            let esymbol = env.SemanticModel.GetSymbolInfo(e).Symbol :?> IPropertySymbol
                            if not (isNull esymbol) then
                                let etyp, emeth = getTypeAndMethod (getMethodOf esymbol)
                                env.Compilation.AddQuotedMethod(etyp, emeth, bundleScope)
                        | e -> 
                            failwithf "Unexpected form in Client-side LINQ lambda body: %s" (e.ToString())

                    | :? MemberAccessExpressionSyntax as e ->
                        let esymbol = env.SemanticModel.GetSymbolInfo(e).Symbol :?> IMethodSymbol
                        if not (isNull esymbol) then
                            let etyp, emeth = getTypeAndMethod esymbol
                            env.Compilation.AddQuotedMethod(etyp, emeth, bundleScope)
                        let pos = getSourcePos e
                        let argTypes = esymbol.Parameters |> Seq.collect argumentTypes
                        for t in argTypes do
                            if t.CanHaveDeserializer then
                                env.Compilation.AddTypeNeedingDeserialization(t, pos, bundleScope)

                    | e -> failwithf "Unexpected form in Client-side LINQ expression: %s" (e.ToString())
            )
        
        match node with 
        | :? InvocationExpressionSyntax as n ->
            let symbol = env.SemanticModel.GetSymbolInfo(n).Symbol :?> IMethodSymbol
            
            if not (isNull symbol) then
                let typ = env.SymbolReader.ReadNamedTypeDefinition symbol.ContainingType
                let meth = env.SymbolReader.ReadMethod symbol
                let requiredFeatures = 
                    symbol.GetAttributes()
                    |> Seq.choose (fun a -> 
                        let atyp = env.SymbolReader.ReadNamedTypeDefinition a.AttributeClass
                        if atyp.Value.FullName = "WebSharper.RequireFeatureAttribute" then
                            let args = env.SymbolReader.AttributeReader.GetCtorArgs a
                            let typeArg = env.SymbolReader.AttributeReader.GetTypeDef args[0]
                            let paramArg = 
                                args 
                                |> Array.tryItem 1 
                                |> Option.map (fun a ->
                                    match a with
                                    | :? ITypeSymbol as t -> 
                                        env.SymbolReader.ReadType t 
                                        |> Reflection.LoadType 
                                        |> box
                                    | _ -> a
                                )
                            try 
                                let loadedType = WebSharper.Core.AST.Reflection.LoadTypeDefinition typeArg
                                Some (System.Activator.CreateInstance(loadedType), paramArg)
                            with _ -> 
                                failwithf "Could not create instance of required feature type %s" typeArg.Value.FullName
                        else
                            None
                    )
                for rf, arg in requiredFeatures do
                    match rf with
                    | :? WebSharper.IBundleExports as ems ->
                        env.Compilation.AddBundleExports(Some (typ, meth), ems, arg, bundleScope)
                    | _ -> ()
                //failwithf "Found InvocationExpression: %s.%s" typ.Value.FullName meth.Value.MethodName
                let jsIndexes = 
                    symbol.Parameters |> Seq.mapi (fun i p ->
                        let hasJSAttr =
                            p.GetAttributes() |> Seq.exists (fun a -> 
                                let atyp = env.SymbolReader.ReadNamedTypeDefinition a.AttributeClass
                                atyp.Value.FullName = "WebSharper.JavaScriptAttribute"
                            )
                        if hasJSAttr then Some i else None
                    )
                    |> Seq.choose id
                    |> Array.ofSeq
                if not (Array.isEmpty jsIndexes) then
                    checkQuotedArgs jsIndexes n.ArgumentList
                    default'()
                else
                    let newBundleScope = 
                        match getBundleMethod (typ, meth, n.ArgumentList.Arguments) with
                        | Ok scope -> scope
                        | Error err ->
                            let pos = getSourcePos n
                            env.Compilation.AddError(Some pos, WebSharper.Compiler.SourceError err)    
                            []
                    Seq.iter (scan (newBundleScope @ bundleScope)) (node.ChildNodes())
             else 
                default'()

        | :? ObjectCreationExpressionSyntax as n ->
            let symbol = env.SemanticModel.GetSymbolInfo(n).Symbol :?> IMethodSymbol

            if not (isNull symbol) then
                if isWebControlType env.SymbolReader symbol.ContainingType then
                    let typ = env.SymbolReader.ReadType symbol.ContainingType
                    let pos = getSourcePos n
                    env.Compilation.AddWebControl(typ, pos, bundleScope)
                else
                    let typ = env.SymbolReader.ReadNamedTypeDefinition symbol.ContainingType
                    let ctor = env.SymbolReader.ReadConstructor symbol
                    //failwithf "Found ObjectCreationExpression: %s" typ.Value.FullName
                    match env.Compilation.TryLookupQuotedConstArgMethod(typ, ctor) with
                    | Some indexes ->
                        checkQuotedArgs indexes n.ArgumentList
                    | _ -> ()      
            default'()
        | _ ->
            default'()

    scan [] node
