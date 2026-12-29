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

module WebSharper.Compiler.CSharp.ProjectReader

open System.Collections.Generic

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.CSharp.Syntax

open WebSharper
open WebSharper.Core
open WebSharper.Core.AST
open WebSharper.Core.Metadata

open WebSharper.Compiler
open WebSharper.Compiler.NotResolved
open WebSharper.Compiler.CommandTools

module A = WebSharper.Compiler.AttributeReader
module R = CodeReader

type private N = NotResolvedMemberKind

type TypeWithAnnotation =
    | TypeWithAnnotation of INamedTypeSymbol * TypeDefinition * A.TypeAnnotation

let annotForTypeOrFile name (annot: A.TypeAnnotation) =
    let mutable annot = annot
    if annot.JavaScriptTypesAndFiles |> List.contains name then
        if not annot.IsForcedNotJavaScript then 
            annot <- { annot with IsJavaScript = true }
    if annot.JavaScriptExportTypesAndFiles |> List.contains name then
        annot <- { annot with IsJavaScriptExport = true }
    annot
    
let rec private getAllTypeMembers (sr: R.SymbolReader) rootAnnot (n: INamespaceSymbol) =
    let rec withNested a (t: INamedTypeSymbol) =
        let thisDef = sr.ReadNamedTypeDefinition t
        let annot =
            t.DeclaringSyntaxReferences |> Seq.fold (fun a r -> 
                let pos = CodeReader.getSourcePosOfSyntaxReference r
                let fileName = System.IO.Path.GetFileName pos.FileName 
                a |> annotForTypeOrFile fileName
            ) (sr.AttributeReader.GetTypeAnnot(a, t.GetAttributes(), t.TypeKind = TypeKind.Interface))
            |> annotForTypeOrFile thisDef.Value.FullName
        //let thisTypeInfo =
        //    match t.TypeKind with
        //    | TypeKind.Interface | TypeKind.Struct | TypeKind.Class ->
        //        Some (sr.ReadNamedTypeDefinition t)
        //    | _ ->
        //        None
        seq {
            //match thisTypeInfo with 
            //| Some (thisDef, annot) ->
            //    yield TypeWithAnnotation (t, thisDef, annot)
            //| _ -> ()
            yield TypeWithAnnotation (t, thisDef, annot)
            for nt in t.GetTypeMembers() do
                yield! withNested annot nt
        }        
    Seq.append 
        (n.GetTypeMembers() |> Seq.collect (withNested rootAnnot))
        (n.GetNamespaceMembers() |> Seq.collect (getAllTypeMembers sr rootAnnot))

let private fixMemberAnnot (sr: R.SymbolReader) (annot: A.TypeAnnotation) (m: IMethodSymbol) (mAnnot: A.MemberAnnotation) =
    match mAnnot.Name with
    | Some mn as smn -> 
        match m.MethodKind with
        | MethodKind.PropertyGet ->
            let p = m.AssociatedSymbol :?> IPropertySymbol
            let hasBackingfield = 
                p.ContainingType.GetMembers().OfType<IFieldSymbol>()
                |> Seq.exists (fun bf -> bf.AssociatedSymbol = m.AssociatedSymbol)
            if hasBackingfield then
                { mAnnot with Name = Some mn } // ; Kind = Some A.MemberKind.InlineJavaScript                    
            else mAnnot
        | MethodKind.PropertySet ->
            let p = m.AssociatedSymbol :?> IPropertySymbol
            if isNull p.GetMethod then mAnnot else
            let hasBackingfield = 
                p.ContainingType.GetMembers().OfType<IFieldSymbol>()
                |> Seq.exists (fun bf -> bf.AssociatedSymbol = m.AssociatedSymbol)
            if hasBackingfield then
                { mAnnot with Name = Some mn } // ; Kind = Some A.MemberKind.InlineJavaScript      
            else
                let a = sr.AttributeReader.GetMemberAnnot(annot, p.GetAttributes())
                if a.Kind = Some A.MemberKind.Stub then
                    { mAnnot with Kind = a.Kind; Name = a.Name }
                elif a.Name = smn then
                    { mAnnot with Name = Some mn } 
                else mAnnot
        | MethodKind.EventRemove ->
            let e = m.AssociatedSymbol
            let a = sr.AttributeReader.GetMemberAnnot(annot, e.GetAttributes())
            if a.Name = smn then
                { mAnnot with Name = Some ("remove_" + mn) } 
            else mAnnot
        | _ -> mAnnot
    | _ -> mAnnot

let private getConstraints (genParams: seq<ITypeParameterSymbol>) (sr: CodeReader.SymbolReader) =
    genParams |> Seq.map (fun p ->
        let annot = sr.AttributeReader.GetTypeParamAnnot(p.GetAttributes())
        {
            Type = annot.Type
            Constraints =
                p.ConstraintTypes |> Seq.map (fun c ->
                    sr.ReadType c
                ) |> List.ofSeq
        }
    ) |> List.ofSeq

let private transformInterface (sr: R.SymbolReader) (annot: A.TypeAnnotation) (intf: INamedTypeSymbol) =
    if intf.TypeKind <> TypeKind.Interface || annot.IsForcedNotJavaScript then None, false else
    let methods = ResizeArray()
    let def =
        match annot.ProxyOf with
        | Some d -> d 
        | _ -> sr.ReadNamedTypeDefinition intf
    let intfMethods =
        intf.GetMembers().OfType<IMethodSymbol>()
        |> Seq.map (fun m ->
            let mAnnot =
                sr.AttributeReader.GetMemberAnnot(annot, m.GetAttributes())
                |> fixMemberAnnot sr annot m
            m, mAnnot
        )
        |> List.ofSeq

    let isNotWSInterface =
        annot.IsStub ||
        Option.isSome annot.Import ||
        not (List.isEmpty annot.Macros) ||
        intfMethods |> List.exists (
            function 
            | (_, { Kind = Some (AttributeReader.MemberKind.Remote _ | AttributeReader.MemberKind.Inline _) })
            | (_, { Import = Some _ }) 
            | (_, { Macros = _ :: _ }) -> true
            | _ -> false
        )

    if isNotWSInterface then None, true else

    let hasExplicitJS =
        annot.IsJavaScript || (intfMethods |> List.exists (fun (_, mAnnot) -> mAnnot.Kind = Some AttributeReader.MemberKind.JavaScript))
    for m, mAnnot in intfMethods do
        if not hasExplicitJS || mAnnot.Kind.IsSome then
            let md = 
                match sr.ReadMember m with
                | Member.Method (_, md) -> md
                | Member.Override (_, md) -> md
                | _ -> failwith "invalid interface member"
            let gc = getConstraints m.TypeParameters sr
            methods.Add(md, mAnnot.Name, gc)
    
    Some (def, 
        {
            StrongName = annot.Name
            Extends = intf.Interfaces |> Seq.map sr.ReadNamedType |> List.ofSeq
            NotResolvedMethods = List.ofSeq methods 
            Generics = getConstraints (CodeReader.allTypeParameters intf) sr
            Type = annot.Type
        }
    ), false

let initDef =
    Hashed {
        MethodName = "init"
        Parameters = []
        ReturnType = VoidType
        Generics = 0
    }

let uncheckedMdl =
    TypeDefinition {
        FullName = "Microsoft.FSharp.Core.Operators+Unchecked"
        Assembly = "FSharp.Core"
    }

let uncheckedEquals =
    Method {
        MethodName = "Equals"
        Parameters = [ TypeParameter 0; TypeParameter 0 ]
        ReturnType = NonGenericType Definitions.Bool
        Generics = 1
    }

let uncheckedHash =
    Method { 
        MethodName = "Hash"
        Parameters = [ TypeParameter 0 ]
        ReturnType = NonGenericType Definitions.Int
        Generics = 1
    }

let private isResourceType (sr: R.SymbolReader) (c: INamedTypeSymbol) =
    c.AllInterfaces |> Seq.exists (fun i ->
        sr.ReadNamedTypeDefinition i = Definitions.IResource
    )

let private getProxyTargetMembers (rcomp: CSharpCompilation) (sr: R.SymbolReader) (typ: TypeDefinition) =
    let rec getPublicMembers includeConstructors (typ: INamedTypeSymbol) =
        seq {
            for m in typ.GetMembers().OfType<IMethodSymbol>() do
                if m.DeclaredAccessibility = Accessibility.Public
                    && (includeConstructors || m.MethodKind <> MethodKind.Constructor)
                then
                    yield m
            match typ.BaseType with
            | null -> ()
            | t -> yield! getPublicMembers false t
        }

    let getInterfaceMembers (typ: INamedTypeSymbol) =
        seq {
            if typ.TypeKind = TypeKind.Interface then
                for t in typ.AllInterfaces do
                    yield! getPublicMembers false t
        }

    rcomp.GetTypeByMetadataName(typ.Value.FullName)
    |> Option.ofObj
    |> Option.map (fun typ ->
        Seq.append (getPublicMembers true typ) (getInterfaceMembers typ)
        |> Seq.choose (fun m ->
            try Some (sr.ReadMember m)
            with _ -> None
        )
        |> Seq.collect (fun m ->
            match m with
            | Member.Override (_, me) -> [ Member.Method (true, me); m ]
            | _ -> [ m ]
        )
        |> HashSet
    )

let rec private isIRequiresResources (sr: R.SymbolReader) (c: INamedTypeSymbol) =
    c.AllInterfaces |> Seq.exists (fun i ->
        i.Name = "IRequiresResources"
    )

let delegateTy, delRemove =
    match <@ System.Delegate.Remove(null, null) @> with
    | FSharp.Quotations.Patterns.Call (_, mi, _) ->
        Reflection.ReadTypeDefinition mi.DeclaringType,
        Reflection.ReadMethod mi
    | _ -> failwith "Expecting a Call pattern"

let TextSpans = R.textSpans
let SaveTextSpans() = R.saveTextSpans <- true

let baseCtor (t: Concrete<TypeDefinition>) c this a =
    if (let fn = t.Entity.Value.FullName in fn = "WebSharper.ExceptionProxy" || fn = "System.Exception") then 
        match a with
        | [] -> Undefined
        | [msg] -> ItemSet(Var this, Value (String "message"), msg)
        | [msg; inner] -> 
            Sequential [
                ItemSet(Var this, Value (String "message"), msg)
                ItemSet(Cast(TSType.Any, Var this), Value (String "inner"), inner)
            ]
        | _ -> failwith "Too many arguments for Error"
    else
        ChainedCtor(true, t, c, a) 

let private nrInline = N.Inline false

/// Decides which auto-properties are compiled to a JavaScript field alone (`Prop`), and which ones have real accessors
/// and a separate field (`Prop$field`), because a class overrides the property with accessor bodies, or a base class has those.
type private AutoProperties(sr: R.SymbolReader, comp: Compilation, types: seq<INamedTypeSymbol>) =

    let hasBody (m: IMethodSymbol) =
        if isNull m then false else
        let m = 
            match m.PartialImplementationPart with
            | null -> m
            | impl -> impl 
        m.DeclaringSyntaxReferences |> Seq.exists (fun r ->
            match r.GetSyntax() with
            | :? AccessorDeclarationSyntax as a -> not (isNull a.Body && isNull a.ExpressionBody)
            | :? ParameterSyntax -> false
            | _ -> true
        )

    let isFromSource (p: IPropertySymbol) = p.DeclaringSyntaxReferences.Length > 0

    /// All accessors are generated by the compiler
    let isAuto (p: IPropertySymbol) =
        not p.IsAbstract && not (hasBody p.GetMethod || hasBody p.SetMethod)

    let overriddenByAccessors = HashSet<ISymbol>(SymbolEqualityComparer.Default)

    do
        for t in types do
            for p in t.GetMembers().OfType<IPropertySymbol>() do
                if p.IsOverride && not p.IsAbstract && not (isAuto p) then
                    let mutable b = p.OverriddenProperty
                    while not (isNull b) do
                        overriddenByAccessors.Add b.OriginalDefinition |> ignore
                        b <- b.OverriddenProperty

    let rec isField (p: IPropertySymbol) =
        let p = p.OriginalDefinition
        if isFromSource p then
            isAuto p && not (overriddenByAccessors.Contains p) && (
                not p.IsOverride || p.OverriddenProperty.IsAbstract || isField p.OverriddenProperty
            )
        else
            let getter = if isNull p.GetMethod then p.SetMethod else p.GetMethod
            match sr.ReadMember getter with
            | Member.Override (_, m)
            | Member.Method (_, m) ->
                match comp.TryLookupClassInfo(sr.ReadNamedTypeDefinition p.ContainingType) with
                | Some (_, cls) ->
                    match cls.Methods.TryGetValue m with
                    | true, { CompiledForm = CompiledMember.Inline _ } -> true
                    | _ -> false
                | _ -> false
            | _ -> false

    /// The property is an auto-property that is compiled to a JavaScript field alone
    member this.IsField(p: IPropertySymbol) = isField p

    /// Checks for a property with a backing field if its accessors have to be compiled as real accessors.
    /// Of properties using the `field` keyword, this is about the accessors without a body.
    member this.HasAccessors(p: IPropertySymbol) =
        not p.IsStatic && (p.IsVirtual || p.IsOverride) && not (isField p)

    /// Checks if the property hides an inherited member (`new`)
    member this.IsHiding(p: IPropertySymbol) =
        let rec hides (t: INamedTypeSymbol) =
            not (isNull t) && (t.GetMembers(p.Name) |> Seq.exists (fun m -> not m.IsStatic) || hides t.BaseType)
        not p.IsStatic && not p.IsOverride && hides p.ContainingType.BaseType

    /// The type and an accessor of the original property overridden by the property
    member this.GetOverridden(p: IPropertySymbol) =
        if p.IsOverride then
            match sr.ReadMember (if isNull p.GetMethod then p.SetMethod else p.GetMethod) with
            | Member.Override (td, m) -> Some (td, m)
            | _ -> None
        else None

let private transformClass (rcomp: CSharpCompilation) (sr: R.SymbolReader) (comp: Compilation) (autoProps: AutoProperties) (thisDef: TypeDefinition) isNotWSInterface (annot: A.TypeAnnotation) (cls: INamedTypeSymbol) =
    let isStruct = cls.TypeKind = TypeKind.Struct
    let isInterface = cls.TypeKind = TypeKind.Interface
    let isClass = cls.TypeKind = TypeKind.Class
    if not (isStruct || isInterface || isClass) then None else

    let thisDef = sr.ReadNamedTypeDefinition cls

    let annot =
        cls.DeclaringSyntaxReferences |> Seq.fold (fun a r -> 
            let pos = CodeReader.getSourcePosOfSyntaxReference r
            let fileName = System.IO.Path.GetFileName pos.FileName 
            a |> annotForTypeOrFile fileName
        ) annot
        |> annotForTypeOrFile thisDef.Value.FullName
    let annot =
        if isNotWSInterface then
            { annot with
                IsStub = true   
            }
        else
            annot

    if isResourceType sr cls then
        if comp.HasGraph then
            let thisRes = comp.Graph.AddOrLookupNode(ResourceNode (thisDef, None))
            for req, p in annot.Requires do
                comp.Graph.AddEdge(thisRes, ResourceNode (req, p |> Option.map ParameterObject.OfObj))
        None
    else    

    let inline csBf thisVar model backingField =
        CodeReader.RoslynTransformer(CodeReader.Environment.New(model, comp, sr, Some thisVar, backingField))

    let inline cs thisVar model =
        CodeReader.RoslynTransformer(CodeReader.Environment.New(model, comp, sr, Some thisVar, None))

    let inline csStatic model =
        CodeReader.RoslynTransformer(CodeReader.Environment.New(model, comp, sr, None, None))

    let clsMembers = ResizeArray()

    let nonPublic = Dictionary<ClassMemberId, Modifiers>()
    /// records a member that is not public, see ClassInfo.NonPublic
    let addAccess key (a: Accessibility) =
        match a with
        | Accessibility.Public | Accessibility.NotApplicable -> ()
        | Accessibility.Protected | Accessibility.ProtectedOrInternal -> nonPublic[key] <- Modifiers.Protected
        | _ -> nonPublic[key] <- Modifiers.Private

    let recordInfo =
        let recSyntax =
            cls.DeclaringSyntaxReferences |> Seq.tryPick (fun x -> 
                match x.SyntaxTree.GetRoot().FindNode(x.Span) with
                | :? RecordDeclarationSyntax as rs -> Some rs
                | _ -> None
            )
        let clSyntax =
            cls.DeclaringSyntaxReferences |> Seq.tryPick (fun x -> 
                match x.SyntaxTree.GetRoot().FindNode(x.Span) with
                | :? ClassDeclarationSyntax as cl when cl.ParameterList <> null -> Some (cl :> TypeDeclarationSyntax)
                | :? StructDeclarationSyntax as st when st.ParameterList <> null -> Some st
                | _ -> None
            )
        match recSyntax with
        | Some syntax ->
            let model = rcomp.GetSemanticModel(syntax.SyntaxTree, false)
            let rdd = RoslynHelpers.RecordDeclarationData.FromNode syntax
            (csStatic model).TransformRecordDeclaration rdd.ParameterList rdd.BaseList rdd.Members |> Some
        | None -> 
            match clSyntax with
            | Some syntax ->
                let model = rcomp.GetSemanticModel(syntax.SyntaxTree, false)
                let parameterList = syntax.ParameterList |> RoslynHelpers.ParameterListData.FromNode |> Some
                let baseList = syntax.BaseList |> Option.ofObj |> Option.map RoslynHelpers.BaseListData.FromNode
                let members = syntax.Members |> Seq.map RoslynHelpers.MemberDeclarationData.FromNode
                (csStatic model).TransformRecordDeclaration parameterList baseList members |> Some
            | None -> None

    /// Parameters of the primary constructor that the constructor stores: of a record, those with a generated property
    /// (not declared in the body or inherited), of a class or struct, those used by its members.
    let storedParameters =
        match recordInfo with
        | None -> []
        | Some ri ->
            ri.PositionalFields |> List.filter (fun (p, _) ->
                cls.GetMembers(if cls.IsRecord then p.Symbol.Name else "<" + p.Symbol.Name + ">P") |> Seq.exists (function
                    | :? IPropertySymbol as ps ->
                        ps.DeclaringSyntaxReferences |> Seq.exists (fun r -> r.GetSyntax() :? ParameterSyntax)
                    | :? IFieldSymbol as fs -> fs.IsImplicitlyDeclared
                    | _ -> false
                )
            )

    let def, proxied =
        match annot.ProxyOf with
        | Some p -> 
            let warn msg =
                comp.AddWarning(Some (CodeReader.getSourcePosOfSyntaxReference cls.DeclaringSyntaxReferences.[0]), SourceWarning msg)
            if cls.DeclaredAccessibility = Accessibility.Public then
                warn "Proxy type should not be public"
            let proxied =
                match getProxyTargetMembers rcomp sr p with
                | Some members -> members
                | None ->
                    warn ("Proxy target type could not be loaded for signature verification: " + p.Value.FullName)
                    HashSet()
            p, Some proxied
        | _ -> thisDef, None

    let thisTyp =
        GenericType def (List.init (Seq.length (CodeReader.allTypeParameters cls)) TypeParameter)

    if annot.IsJavaScriptExport then
        comp.AddJavaScriptExport (ExportNode (TypeNode def))

    let members = cls.GetMembers()

    let getUnresolved (mem: option<IMethodSymbol>) (mAnnot: A.MemberAnnotation) kind compiled expr = 
        let refArgs =
            match mem with 
            | None -> None
            | Some m ->
                // C# passes `ref`, `out` and `in` arguments as full references (get and set), and reads `out`
                // parameters after setting them: they are typed as ByRef, no InRef/OutRef optimization
                let ra =
                    m.Parameters |> Seq.map (fun p ->
                        match p.Type with
                        | :? IArrayTypeSymbol when p.IsParams && m.MethodKind <> MethodKind.Constructor -> RestArg
                        | _ -> NotOptimizedFuncArg
                    )
                    |> List.ofSeq
                if ra |> List.forall (fun o -> o = NotOptimizedFuncArg) then None else Some ra
        {
            Kind = kind
            StrongName = mAnnot.Name
            Generics =
                match mem with
                | None -> []
                | Some m -> getConstraints m.TypeParameters sr
            Macros = mAnnot.Macros
            Generator = 
                match mAnnot.Kind with
                | Some (A.MemberKind.Generated (g, p)) -> Some (g, p)
                | _ -> None
            Compiled = compiled 
            Pure = mAnnot.Pure
            Body = expr
            Requires = mAnnot.Requires
            FuncArgs = refArgs
            Args = []
            Warn = mAnnot.Warn
            JavaScriptOptions = mAnnot.JavaScriptOptions
        }

    /// Private and internal members of a proxy are helpers of its own code, without a counterpart in the proxied type
    let isVisible (mem: IMethodSymbol) =
        not (mem.DeclaredAccessibility = Accessibility.Private || mem.DeclaredAccessibility = Accessibility.Internal)

    let addMethod (mem: option<IMethodSymbol * Member>) (mAnnot: A.MemberAnnotation) (mdef: Method) kind compiled expr =
        match proxied, mem with
        | Some ms, Some (mem, memdef) ->
            if not (ms.Contains memdef) && isVisible mem then
                let candidates =
                    let n = mdef.Value.MethodName
                    match memdef with
                    | Member.Method (i, _) ->
                        ms |> Seq.choose (fun m ->
                            match m with
                            | Member.Method (mi, m) -> if mi = i && m.Value.MethodName = n then Some (string m.Value) else None
                            | Member.Override (_, m) -> if i && m.Value.MethodName = n then Some (string m.Value) else None 
                            | _ -> None 
                        )    
                    | Member.Override _ ->
                        ms |> Seq.choose (fun m ->
                            match m with
                            | Member.Method (true, m) -> if m.Value.MethodName = n then Some (string m.Value) else None
                            | Member.Override (_, m) -> if m.Value.MethodName = n then Some (string m.Value) else None 
                            | _ -> None 
                        )    
                    | Member.Implementation (intf, _) ->
                        ms |> Seq.choose (fun m ->
                            match m with
                            | Member.Implementation (i, m) -> if i = intf && m.Value.MethodName = n then Some (i.Value.FullName + string m.Value) else None 
                            | _ -> None 
                        )  
                    | _ -> Seq.empty  
                    |> List.ofSeq
                if List.isEmpty candidates then
                    let msg = "Proxy member do not match any member names of target class."
                    comp.AddWarning(Some (CodeReader.getSourcePosOfSyntaxReference mem.DeclaringSyntaxReferences.[0]), SourceWarning msg)
                else 
                    let msg = sprintf "Proxy member do not match any member signatures of target class %s. Current: %s, candidates: %s" (string def.Value) (string mdef.Value) (String.concat ", " candidates)
                    comp.AddWarning(Some (CodeReader.getSourcePosOfSyntaxReference mem.DeclaringSyntaxReferences.[0]), SourceWarning msg)
        | _ -> ()
        if mAnnot.IsJavaScriptExport then
            comp.AddJavaScriptExport (ExportNode (MethodNode (def, mdef)))
        match mem, kind with
        | _, N.Implementation _ -> () // an interface implementation is keyed by the interface method
        | Some (m, _), _ -> addAccess (MethodId mdef) m.DeclaredAccessibility
        | _ -> ()
        clsMembers.Add (NotResolvedMember.Method (mdef, (getUnresolved (mem |> Option.map fst) mAnnot kind compiled expr)))
        
    let addConstructor (mem: option<IMethodSymbol * Member>) (mAnnot: A.MemberAnnotation) (cdef: Constructor) kind compiled expr =
        match proxied, mem with
        | Some ms, Some (mem, memdef) ->
            if cdef.Value.CtorParameters.Length > 0 && not (ms.Contains memdef) then
                let candidates = 
                    ms |> Seq.choose (function Member.Constructor c -> Some c | _ -> None)
                    |> Seq.map (fun m -> string m.Value) |> List.ofSeq
                if isVisible mem then
                    let msg = sprintf "Proxy constructor do not match any constructor signatures of target class. Current: %s, candidates: %s" (string cdef.Value) (String.concat ", " candidates)
                    comp.AddWarning(Some (CodeReader.getSourcePosOfSyntaxReference mem.DeclaringSyntaxReferences.[0]), SourceWarning msg)
        | _ -> ()
        if mAnnot.IsJavaScriptExport then
            comp.AddJavaScriptExport (ExportNode (ConstructorNode (def, cdef)))
        mem |> Option.iter (fun (m, _) -> addAccess (ConstructorId cdef) m.DeclaredAccessibility)
        clsMembers.Add (NotResolvedMember.Constructor (cdef, (getUnresolved (mem |> Option.map fst) mAnnot kind compiled expr)))

    let inits = ResizeArray()                                               
    let staticInits = ResizeArray()                                               
    let initThisVar = Id.NewThis()

    let implicitImplementations = System.Collections.Generic.Dictionary()
    if annot.IsJavaScript then
        let interfaces =
            cls.Interfaces |> Seq.collect (fun intf -> Seq.append (Seq.singleton intf) intf.AllInterfaces) |> Seq.distinct
        for intf in interfaces do
            for meth in intf.GetMembers().OfType<IMethodSymbol>() do
                let impl = cls.FindImplementationForInterfaceMember(meth) :?> IMethodSymbol
                if not (isNull impl) && impl.ExplicitInterfaceImplementations.Length = 0 then 
                    Dict.addToMulti implicitImplementations impl (intf, meth)

    let thisType = Generic def (List.init (Seq.length (CodeReader.allTypeParameters cls)) TypeParameter)
    let unionDeclaration =
        cls.DeclaringSyntaxReferences |> Seq.exists (fun r -> r.GetSyntax() :? UnionDeclarationSyntax)
    let unionBackingField() =
        members.OfType<IFieldSymbol>() |> Seq.find (fun f ->
            match f.AssociatedSymbol with
            | :? IPropertySymbol as p -> p.Name = "Value"
            | _ -> false)

    for mem in members do
        match mem with
        | :? IPropertySymbol as p ->
            if p.IsAbstract || p.IsIndexer then () else
            let pAnnot = sr.AttributeReader.GetMemberAnnot(annot, (if isNull p.GetMethod then p.SetMethod else p.GetMethod).GetAttributes())
            match pAnnot.Kind with
            | Some A.MemberKind.JavaScript ->
                let decls = p.DeclaringSyntaxReferences
                if decls.Length = 0 then () else
                let syntax = decls.[0].GetSyntax()
                let model = rcomp.GetSemanticModel(syntax.SyntaxTree, false)
                match syntax with
                | :? PropertyDeclarationSyntax as pdSyntax ->
                    let data =
                        pdSyntax |> RoslynHelpers.PropertyDeclarationData.FromNode
                    let backingfield = 
                        members.OfType<IFieldSymbol>()
                        |> Seq.tryFind (fun bf -> bf.AssociatedSymbol = p)
                    match backingfield with
                    | Some bf ->                    
                        if not p.IsWriteOnly then
                            // set initial value of backing field
                            let b = 
                                match data.Initializer with
                                | Some i ->
                                    i |> (cs initThisVar model).TransformEqualsValueClause
                                | None when p.Type.TypeKind = TypeKind.TypeParameter ->
                                    // like a field of a type parameter type, see TransformVariableDeclarator
                                    Value Null
                                | None -> 
                                    DefaultValueOf (sr.ReadType p.Type)
                            if p.IsStatic then
                                staticInits.Add <| FieldSet(None, NonGeneric def, bf.Name, b)
                            else
                                inits.Add <| FieldSet(Some (Var initThisVar), NonGeneric def, bf.Name, b)
                            // auto-add init methods if no explicit setter exists
                            if isNull p.SetMethod then
                                let getter = sr.ReadMethod p.GetMethod
                                let setter = CodeReader.setterOf (NonGeneric getter)
                                let body = 
                                    if p.IsStatic then
                                        FieldSet(None, NonGeneric def, bf.Name, Hole 0)
                                    else
                                        FieldSet(Some (Hole 0), NonGeneric def, bf.Name, Hole 1)
                                addMethod None pAnnot setter.Entity nrInline false body
                    | None -> ()
                | :? ParameterSyntax as pSyntax ->  // positional record property
                    //let data =
                    //    pSyntax |> RoslynHelpers.ParameterData.FromNode
                    () 
                | :? UnionDeclarationSyntax when p.IsImplicitlyDeclared -> ()
                | _ -> failwithf "Unexpected property declaration kind: %s" (System.Enum.GetName(typeof<SyntaxKind>, syntax.Kind))
            | _ -> ()
        | :? IFieldSymbol as f -> 
            let fAnnot = sr.AttributeReader.GetMemberAnnot(annot, f.GetAttributes())
            // TODO: check multiple declarations on the same line
            match fAnnot.Kind with
            | Some A.MemberKind.JavaScript ->
                let decls = f.DeclaringSyntaxReferences
                if decls.Length = 0 then () else
                let syntax = decls.[0].GetSyntax()
                let model = rcomp.GetSemanticModel(syntax.SyntaxTree, false)
                match syntax with
                | :? VariableDeclaratorSyntax as v ->
                    let x, e =
                        RoslynHelpers.VariableDeclaratorData.FromNode v
                        |> (cs initThisVar model).TransformVariableDeclarator
                    
                    if f.IsStatic then 
                        staticInits.Add <| FieldSet(None, thisType, x.Name.Value, e)
                    else
                        inits.Add <| FieldSet(Some (Var initThisVar), thisType, x.Name.Value, e)
                | _ -> 
//                    let _ = syntax :?> VariableDeclarationSyntax
                    ()
            | _ -> ()
        | _ -> ()

    /// Initializers that use a parameter of the primary constructor only run in that constructor
    let initsUseParameters =
        match recordInfo with
        | None -> false
        | Some ri ->
            let names = ri.PositionalFields |> Seq.map (fun (p, _) -> "<" + p.Symbol.Name + ">P") |> Set
            let mutable found = false
            let visitor =
                { new Visitor() with
                    override this.VisitFieldGet(o, t, n) =
                        if names.Contains n then found <- true
                        base.VisitFieldGet(o, t, n)
                }
            inits |> Seq.iter visitor.VisitExpression
            found

    let hasInit =
        if inits.Count = 0 || initsUseParameters then false else 
        Function([], Some initThisVar, None, ExprStatement (Sequential (inits |> List.ofSeq)))
        |> addMethod None A.MemberAnnotation.BasicJavaScript initDef N.Instance false
        // field initializers, called by the constructors
        nonPublic[MethodId initDef] <- Modifiers.Private
        true

    // default(S) of a struct with its own parameterless constructor must not run it:
    // `$default` creates an instance with the default values of the fields
    if isStruct && cls.InstanceConstructors |> Seq.exists (fun c -> c.Parameters.IsEmpty && not c.IsImplicitlyDeclared) then
        let r = Id.New("r", mut = false)
        Function([], None, None,
            Block [
                VarDeclaration(r, CopyCtor(def, Object []))
                if hasInit then ExprStatement (Call(Some (Var r), thisType, NonGeneric initDef, []))
                Return (Var r)
            ])
        |> addMethod None A.MemberAnnotation.BasicJavaScript CompilationHelpers.Definitions.StructDefault N.Static false

    let staticInit =
        if staticInits.Count = 0 then None else
        ExprStatement (Sequential (staticInits |> List.ofSeq)) |> Some

    let mutable hasStubMember = false
    let mutable hasNonStubMember = false

    let baseCls =
        if cls.IsValueType || cls.IsStatic then
            None
        elif annot.Prototype = Some false then
            cls.BaseType |> sr.ReadNamedType |> ignoreSystemObject
        else
            cls.BaseType |> sr.ReadNamedType |> Some

    /// C# runs instance field initializers before the base constructor call.
    /// JavaScript does not allow using `this` before super(), but initializers cannot
    /// refer to `this` either, so their values are computed into variables before the
    /// base constructor call and assigned after it. Constant values and classes deriving
    /// from System.Object directly call the init method after the base constructor.
    let withFieldInits (thisVar: Id) (chained: Statement) =
        if not hasInit then chained else
        let hasRealBase =
            match baseCls with
            | Some b -> b.Entity.Value.FullName <> "System.Object"
            | None -> false
        let rec isConstant e = 
            match IgnoreExprSourcePos e with
            | Value _ | Undefined | DefaultValueOf _ -> true
            | Cast (_, e) | Coerce (e, _, _) -> isConstant e
            | _ -> false
        let needsReorder =
            hasRealBase && inits |> Seq.exists (function FieldSet(_, _, _, e) -> not (isConstant e) | _ -> true)
        if needsReorder then
            let before, after =
                inits |> List.ofSeq |> List.map (fun i ->
                    match ReplaceId(initThisVar, thisVar).TransformExpression i with
                    | FieldSet(Some o, t, n, e) when not (isConstant e) ->
                        let v = Id.New(n, mut = false)
                        Some (VarDeclaration(v, e)), FieldSet(Some o, t, n, Var v)
                    | i -> None, i
                )
                |> List.unzip
            CombineStatements [
                yield! List.choose id before
                yield chained
                yield! after |> List.map ExprStatement
            ]
        else
            CombineStatements [
                chained
                ExprStatement <| Call(Some (Var thisVar), thisType, NonGeneric initDef, [])
            ]

    /// Like `withFieldInits` for the primary constructor: initializers can use its parameters
    let withPrimaryFieldInits (thisVar: Id) (chained: Statement) (setParameterFields: Statement) (ri: CodeReader.CSharpRecord) =
        if not initsUseParameters then CombineStatements [ withFieldInits thisVar chained; setParameterFields ] else
        let parameters = ri.PositionalFields |> Seq.map (fun (p, _) -> "<" + p.Symbol.Name + ">P", p.ParameterId) |> dict
        let parameterFields =
            if cls.IsRecord then Set.empty else storedParameters |> List.map (fun (p, _) -> "<" + p.Symbol.Name + ">P") |> Set
        let mutable inFunction = false
        // if a function in the initializer uses a parameter that has a field, then it uses the field, as members can change
        // it: the initializer then runs after the base constructor
        let mutable usesField = false
        let transformInit i =
            { new Transformer() with
                override this.TransformFieldGet(o, t, n) =
                    match parameters.TryGetValue n with
                    | true, _ when inFunction && parameterFields.Contains n ->
                        usesField <- true
                        base.TransformFieldGet(o, t, n)
                    | true, p -> Var p
                    | _ -> base.TransformFieldGet(o, t, n)
                override this.TransformFunction(args, thisVar, ret, body) =
                    let outer = inFunction
                    inFunction <- true
                    let res = base.TransformFunction(args, thisVar, ret, body)
                    inFunction <- outer
                    res
            }.TransformExpression i
        let hasRealBase =
            match baseCls with
            | Some b -> b.Entity.Value.FullName <> "System.Object"
            | None -> false
        let before, after =
            inits |> List.ofSeq |> List.map (fun i ->
                usesField <- false
                match ReplaceId(initThisVar, thisVar).TransformExpression i |> transformInit with
                | FieldSet(Some o, t, n, e) as i ->
                    match IgnoreExprSourcePos e with
                    | Value _ | Undefined | DefaultValueOf _ | Var _ -> None, i
                    | _ when hasRealBase && not usesField ->
                        let v = Id.New(n, mut = false)
                        Some (VarDeclaration(v, e)), FieldSet(Some o, t, n, Var v)
                    | _ -> None, i
                | i -> None, i
            )
            |> List.unzip
        CombineStatements [
            yield! List.choose id before
            yield chained
            yield setParameterFields
            yield! after |> List.map ExprStatement
        ]

    let getDefImpl (meth: Method) =
        Method {
            meth.Value with
                MethodName = meth.Value.MethodName + "_Def"
        }

    let implements =
        cls.AllInterfaces |> Seq.map sr.ReadNamedType |> List.ofSeq

    for meth in members.OfType<IMethodSymbol>() do
        let meth = 
            match meth.PartialImplementationPart with
            | null -> meth
            | impl -> impl 
        let attrs =
            match meth.MethodKind with
            | MethodKind.PropertyGet
            | MethodKind.PropertySet
            | MethodKind.EventAdd
            | MethodKind.EventRemove ->
                Seq.append (meth.AssociatedSymbol.GetAttributes()) (meth.GetAttributes()) 
            | _ -> meth.GetAttributes() :> _
        let decls = meth.DeclaringSyntaxReferences
        let mAnnot =
            sr.AttributeReader.GetMemberAnnot(annot, attrs)
            |> fixMemberAnnot sr annot meth
        let sourcePos() =
            if decls.Length > 0 then
                Some (CodeReader.getSourcePosOfSyntaxReference decls.[0])
            else None
        let error m = comp.AddError(sourcePos(), SourceError m)
        let warn m = comp.AddWarning(sourcePos(), SourceWarning m)
        
        let skipCompGen = 
            meth.IsImplicitlyDeclared &&
                match meth.Name with
                | "PrintMembers" -> true
                | _ -> false

        if skipCompGen then () else

        match mAnnot.Kind with
        | Some (A.MemberKind.JavaScript | A.MemberKind.InlineJavaScript) when Option.isSome mAnnot.Import && not (meth.IsExtern || meth.IsAbstract) ->
            warn A.ImportIgnoredWarning
        | _ -> ()
                
        match mAnnot.Kind with
        | Some A.MemberKind.Stub ->
            hasStubMember <- true
            let memdef = sr.ReadMember meth
            let hasParamArray = meth.Parameters.Length > 0 && meth.Parameters.[meth.Parameters.Length - 1].IsParams
            match memdef with
            | Member.Method (isInstance, mdef) ->
                let expr, err = Stubs.GetMethodInline comp.AssemblyName annot mAnnot false isInstance hasParamArray def mdef
                err |> Option.iter error
                addMethod (Some (meth, memdef)) mAnnot mdef nrInline true expr
            | Member.Constructor cdef ->
                let expr = Stubs.GetConstructorInline comp.AssemblyName annot mAnnot hasParamArray def cdef
                //err |> Option.iter error
                addConstructor (Some (meth, memdef)) mAnnot cdef nrInline true expr
            | Member.Implementation _ -> error "Implementation method can't have Stub attribute"
            | Member.Override _ -> error "Virtual or override method can't have Stub attribute"
            | Member.StaticConstructor -> error "Static constructor can't have Stub attribute"
        | Some kind ->
            match kind with
            | A.MemberKind.Remote _ -> ()
            | _ when meth.IsImplicitlyDeclared -> ()
            | _ -> hasNonStubMember <- true
            let memdef = sr.ReadMember meth
            
            if kind = A.MemberKind.JavaScript && meth.IsAbstract then
                match memdef with
                | Member.Method (isInstance, mdef) ->
                    if not isInstance then failwith "Abstract method should not be static" 
                    addMethod (Some (meth, memdef)) mAnnot mdef N.Abstract true Undefined
                | _ -> failwith "Member kind not expected for astract method"
            else

            let mutable makeInline = false
            let getParsed() =                 
                let thisVar = Id.NewThis()
                // `EqualityContract` of a record is `typeof(R)` in .NET. `typeof` has no
                // translation, so use the runtime class: it compares the same way, by identity.
                let recordEqualityContract () =
                    {
                        IsStatic = false
                        Parameters = []
                        This = Some thisVar
                        Body = Return (ItemGet(Appl(Global [ "Object"; "getPrototypeOf" ], [ Var thisVar ], Purity.Pure, Some 1), Value (String "constructor"), Purity.Pure))
                        IsAsync = false
                        ReturnType = sr.ReadType meth.ReturnType
                    } : CodeReader.CSharpMethod
                // copy constructor of a record, used by `<Clone>$`
                let recordCopyCtor (ri: CodeReader.CSharpRecord) =
                    let o = CodeReader.CSharpParameter.New ("o", thisTyp)
                    let baseCall =
                        // the base record from the symbol: `ri.BaseCall` is only known when the base list passes arguments
                        let bTyp =
                            match cls.BaseType with
                            | null -> NonGeneric Definitions.Obj
                            | b -> sr.ReadNamedType b
                        if isStruct then Empty
                        elif bTyp.Entity = Definitions.Obj then
                            ExprStatement (baseCtor bTyp (ConstructorInfo.Default()) thisVar [])
                        else
                            let bCtor =
                                Hashed {
                                    CtorParameters = [ GenericType bTyp.Entity (List.init bTyp.Generics.Length TypeParameter) ]
                                }
                            ExprStatement (baseCtor bTyp bCtor thisVar [ Var o.ParameterId ])
                    let copyProperty getter =
                        let setter = CodeReader.setterOf (NonGeneric getter)
                        Call(Some (Var thisVar), NonGeneric def, setter, [Call (Some (Var o.ParameterId), NonGeneric def, NonGeneric getter, [])])
                    let isAutoProperty (p: IPropertySymbol) =
                        p.DeclaringSyntaxReferences |> Seq.exists (fun r ->
                            match r.GetSyntax() with
                            | :? PropertyDeclarationSyntax as pd ->
                                not p.IsAbstract && isNull pd.ExpressionBody && not (isNull pd.AccessorList)
                                && pd.AccessorList.Accessors |> Seq.forall (fun a -> isNull a.Body && isNull a.ExpressionBody)
                            | _ -> false)
                    let b =
                        [
                            for (_, getter) in storedParameters do
                                yield copyProperty getter
                            for f in ri.OtherFields do
                                match f with
                                | CodeReader.CSharpRecordProperty (pSymbol, getter) ->
                                    if not pSymbol.IsStatic && isAutoProperty pSymbol then yield copyProperty getter
                                | CodeReader.CSharpRecordField (fSymbol, _) ->
                                    if not fSymbol.IsStatic && not fSymbol.IsConst then
                                        yield FieldSet(Some (Var thisVar), NonGeneric def, fSymbol.Name, FieldGet(Some (Var o.ParameterId), NonGeneric def, fSymbol.Name))
                        ] |> Sequential |> ExprStatement
                    {
                        IsStatic = false
                        Parameters = [ o ]
                        This = Some thisVar
                        Body = CombineStatements [ baseCall; b ]
                        IsAsync = false
                        ReturnType = Unchecked.defaultof<Type>
                    } : CodeReader.CSharpMethod
                if decls.Length > 0 then
                    try
                        let syntax = decls.[0].GetSyntax()
                        let model = rcomp.GetSemanticModel(syntax.SyntaxTree, false)
                        let useDefaultValues (pars: CodeReader.CSharpParameter list) body =
                            let defValues = 
                                pars |> List.choose (fun p ->
                                    p.DefaultValue |> Option.map (fun v -> p.ParameterId, p.Type, v)
                                )
                            if List.isEmpty defValues then body else
                                CombineStatements [
                                    ExprStatement <| 
                                        Sequential [ for i, t, v in defValues -> VarSet(i, Coalesce(Var i, t, v)) ]
                                    body
                                ]    
                        let fixMethod (m: CodeReader.CSharpMethod) =
                            let b1 = 
                                let defValues = 
                                    m.Parameters |> List.choose (fun p ->
                                        p.DefaultValue |> Option.map (fun v -> p.ParameterId, v)
                                    )
                                if List.isEmpty defValues then m.Body else
                                    CombineStatements [
                                        ExprStatement <| 
                                            Sequential [ for i, v in defValues -> VarSet(i, Conditional (Var i ^=== Undefined, v, Var i)) ]
                                        m.Body
                                    ]    
                            let b2 =
                                match Continuation.iteratorBody m.ReturnType (m.Parameters |> List.map (fun p -> p.ParameterId)) b1 with
                                | Some b -> b
                                | None ->
                                if m.IsAsync then
                                    match Continuation.asyncToNative (sr.ReadAsyncReturnKind meth) (sr.AsyncResultMayBeThenable meth) b1 with
                                    | Some b -> b
                                    | None ->
                                    let b = 
                                        b1 |> Continuation.addLastReturnIfNeeded Undefined
                                        |> Continuation.AwaitTransformer().TransformStatement 
                                        |> BreakStatement
                                        |> Scoping.fix
                                        |> Continuation.FreeNestedGotos().TransformStatement
                                    let labels = Continuation.CollectLabels.Collect b
                                    Continuation.AsyncTransformer(labels, sr.ReadAsyncReturnKind meth).TransformMethodBody(b)
                                else 
                                    // let/const give a new binding on each loop iteration, the loop bodies
                                    // only need wrapping when gotos make the method a state machine
                                    let b = b1 |> Scoping.forwardGotosToBreaks
                                    if Continuation.HasGotos.Check b then
                                        b |> Scoping.fix |> Continuation.eliminateGotos
                                    else b
                            { m with Body = b2 }
                        let backingField() = 
                            members.OfType<IFieldSymbol>()
                            |> Seq.tryFind (fun bf -> bf.AssociatedSymbol = meth.AssociatedSymbol)
                        match syntax with
                        | :? MethodDeclarationSyntax as syntax ->
                            syntax
                            |> RoslynHelpers.MethodDeclarationData.FromNode 
                            |> (cs thisVar model).TransformMethodDeclaration
                            |> fixMethod
                        | :? AccessorDeclarationSyntax as syntax ->
                            let data =
                                syntax
                                |> RoslynHelpers.AccessorDeclarationData.FromNode 
                            let hasBody =
                                data.Body.IsSome || data.ExpressionBody.IsSome
                            if not hasBody then 
                                makeInline <- not (autoProps.HasAccessors(meth.AssociatedSymbol :?> IPropertySymbol))
                            data
                            |> (csBf thisVar model (backingField())).TransformAccessorDeclaration
                            |> fixMethod
                        | :? ArrowExpressionClauseSyntax as syntax ->
                            syntax
                            |> RoslynHelpers.ArrowExpressionClauseData.FromNode 
                            |> (csBf thisVar model (backingField())).TransformArrowExpressionClauseAsMethod meth
                            |> fixMethod
                        | :? ConstructorDeclarationSyntax as syntax ->
                            let c =
                                syntax
                                |> RoslynHelpers.ConstructorDeclarationData.FromNode 
                                |> (cs thisVar model).TransformConstructorDeclaration
                            let chained =
                                match c.Initializer with
                                | Some (CodeReader.BaseInitializer (bTyp, bCtor, args, reorder)) ->
                                    match baseCls with
                                    //| Some t when t.Entity.Value.FullName = "System.Exception" ->
                                    //   ExprStatement (Sequential [ ChainedCtor(true, None, bTyp, bCtor, args) |> reorder; restorePrototype ])
                                    | Some _ ->
                                       ExprStatement (ChainedCtor(true, bTyp, bCtor, args) |> reorder)
                                    | _ -> Empty
                                | Some (CodeReader.ThisInitializer (bCtor, args, reorder)) ->
                                    ExprStatement (ChainedCtor(false, thisType, bCtor, args) |> reorder)
                                | None -> 
                                    match baseCls with
                                    | Some bTyp ->
                                        ExprStatement (ChainedCtor(true, bTyp, ConstructorInfo.Default(), []))
                                    | None ->
                                        Empty
                            let b = 
                                if meth.IsStatic then
                                    match staticInit with
                                    | Some si -> 
                                        CombineStatements [ si; c.Body ]
                                    | _ -> c.Body
                                else
                                    match c.Initializer with
                                    | Some (CodeReader.ThisInitializer _) -> CombineStatements [ chained; c.Body ]
                                    | _ ->
                                    CombineStatements [ withFieldInits thisVar chained; c.Body ]
                            {
                                IsStatic = meth.IsStatic
                                Parameters = c.Parameters
                                This = if meth.IsStatic then None else Some thisVar
                                Body = b |> useDefaultValues c.Parameters
                                IsAsync = false
                                ReturnType = Unchecked.defaultof<Type>
                            } : CodeReader.CSharpMethod
                        | :? OperatorDeclarationSyntax as syntax -> 
                            syntax
                            |> RoslynHelpers.OperatorDeclarationData.FromNode 
                            |> (cs thisVar model).TransformOperatorDeclaration
                            |> fixMethod
                        | :? ConversionOperatorDeclarationSyntax as syntax -> 
                            syntax
                            |> RoslynHelpers.ConversionOperatorDeclarationData.FromNode 
                            |> (cs thisVar model).TransformConversionOperatorDeclaration
                            |> fixMethod
                        | :? UnionDeclarationSyntax when meth.IsImplicitlyDeclared && meth.MethodKind = MethodKind.PropertyGet ->
                            makeInline <- true
                            {
                                IsStatic = false
                                Parameters = []
                                This = Some thisVar
                                Body = Return(FieldGet(Some (Var thisVar), thisType, (unionBackingField()).Name))
                                IsAsync = false
                                ReturnType = sr.ReadType meth.ReturnType
                            } : CodeReader.CSharpMethod
                        | :? RecordDeclarationSyntax
                        | :? ClassDeclarationSyntax
                        | :? StructDeclarationSyntax when Option.isSome recordInfo ->
                            let ri = recordInfo |> Option.get
                            let getterOf o getter = Call(Some o, NonGeneric def, NonGeneric getter, [])
                            let useGetter getter = getterOf (Var thisVar) getter
                            //let cString s = Value (String s) 
                            let getAllValues ofObj =
                                seq {
                                    for (p, getter) in ri.PositionalFields do
                                        yield p.Symbol.Name, getterOf ofObj getter
                                    for p in ri.OtherFields do
                                        match p with 
                                        | CodeReader.CSharpRecordProperty (pSymbol, getter) ->
                                            yield pSymbol.Name, getterOf ofObj getter
                                        | CodeReader.CSharpRecordField (fSymbol, _) ->
                                            yield fSymbol.Name, FieldGet(Some ofObj, NonGeneric def, fSymbol.Name) 
                                }    
                            // EqualityComparer<T>.Default compares arrays by reference
                            let isArrayValue (t: ITypeSymbol) = not (isNull t) && t.TypeKind = TypeKind.Array
                            let valueTypes =
                                [
                                    for (p, _) in ri.PositionalFields do
                                        yield isArrayValue p.Symbol.Type
                                    for p in ri.OtherFields do
                                        match p with
                                        | CodeReader.CSharpRecordProperty (pSymbol, _) -> yield isArrayValue pSymbol.Type
                                        | CodeReader.CSharpRecordField (fSymbol, _) -> yield isArrayValue fSymbol.Type
                                ]
                            // .NET's PrintMembers: public instance fields and readable properties, base record first
                            let printedMembers ofObj =
                                let rec chain (t: INamedTypeSymbol) =
                                    if isNull t || not t.IsRecord then [] else chain t.BaseType @ [ t ]
                                [
                                    for t in chain cls do
                                        let tDef = sr.ReadNamedTypeDefinition t
                                        for m in t.GetMembers() do
                                            match m with
                                            | :? IPropertySymbol as ps when
                                                ps.DeclaredAccessibility = Accessibility.Public && not ps.IsStatic && not ps.IsOverride
                                                && not ps.IsIndexer && not (isNull ps.GetMethod) && ps.Name <> "EqualityContract" ->
                                                yield ps.Name, Call(Some ofObj, NonGeneric tDef, NonGeneric (sr.ReadMethod ps.GetMethod), [])
                                            | :? IFieldSymbol as fs when
                                                fs.DeclaredAccessibility = Accessibility.Public && not fs.IsStatic
                                                && not fs.IsConst && not fs.IsImplicitlyDeclared ->
                                                yield fs.Name, FieldGet(Some ofObj, NonGeneric tDef, fs.Name)
                                            | _ -> ()
                                ]
                            let eq x y =
                                let eqM =
                                    Hashed {
                                        MethodName = "Equals"
                                        Parameters = [ thisTyp ] 
                                        ReturnType = NonGenericType Definitions.Bool
                                        Generics = 0
                                    }
                                Call(Some x, NonGeneric def, NonGeneric eqM, [y])    
                            // `(object)x == y || (x?.Equals(y) ?? false)`: a null record is only equal to null
                            let opEq x y =
                                if isStruct then eq x y else
                                Binary(Binary(x, BinaryOperator.``===``, y), BinaryOperator.``||``,
                                    Binary(Binary(x, BinaryOperator.``!=``, Value Null), BinaryOperator.``&&``, eq x y))
                            match meth.Name with
                            | "Deconstruct" ->
                                let b =    
                                    ri.PositionalFields |> List.map (fun (p, getter) ->
                                        SetRef (Var p.ParameterId) (useGetter getter)
                                    ) |> Sequential |> ExprStatement
                                {
                                    IsStatic = false
                                    Parameters = ri.PositionalFields |> List.map fst
                                    This = Some thisVar
                                    Body = b
                                    IsAsync = false
                                    ReturnType = Type.VoidType
                                } : CodeReader.CSharpMethod
                            | "ToString" ->
                                let b =
                                    match printedMembers (Var thisVar) with
                                    | [] -> Value (String (cls.Name + " { }")) |> Return
                                    | members ->
                                        let value v =
                                            // StringBuilder.Append(object): null appends nothing
                                            let i = Id.New(mut = false)
                                            Let(i, v, Conditional(Var i ^== Value Null, Value (String ""), Var i))
                                        members
                                        |> List.mapi (fun i (name, v) ->
                                            Value (String ((if i = 0 then cls.Name + " { " else ", ") + name + " = ")) ^+ value v)
                                        |> List.reduce (^+)
                                        |> fun e -> e ^+ Value (String " }")
                                        |> Return
                                    //let vals =
                                    //    getAllValues This
                                    //    |> Seq.indexed
                                    //    |> Array.ofSeq
                                    //seq {
                                    //    cString cls.Name 
                                    //    cString " { "
                                    //    for i, (name, v) in vals do
                                    //        cString name  
                                    //        cString " = "
                                    //        v
                                    //        if i < vals.Length - 1 then
                                    //            cString ", "
                                    //    cString " }"
                                    //} |> Seq.reduce (^+)
                                    //|> Return
                                {
                                    IsStatic = false
                                    Parameters = []
                                    This = Some thisVar
                                    Body = b
                                    IsAsync = false
                                    ReturnType = NonGenericType Definitions.String
                                } : CodeReader.CSharpMethod
                            | "op_Inequality" ->
                                // named and typed, for the TypeScript declarations
                                let x = CodeReader.CSharpParameter.New ("left", thisTyp)
                                let y = CodeReader.CSharpParameter.New ("right", thisTyp)
                                let b =
                                    Unary(UnaryOperator.Not, opEq (Var x.ParameterId) (Var y.ParameterId)) |> Return
                                {
                                    IsStatic = true
                                    Parameters = [ x; y ]
                                    This = None
                                    Body = b
                                    IsAsync = false
                                    ReturnType = NonGenericType Definitions.Bool
                                } : CodeReader.CSharpMethod                                
                            | "op_Equality" ->
                                // named and typed, for the TypeScript declarations
                                let x = CodeReader.CSharpParameter.New ("left", thisTyp)
                                let y = CodeReader.CSharpParameter.New ("right", thisTyp)
                                let b =
                                    opEq (Var x.ParameterId) (Var y.ParameterId) |> Return
                                {
                                    IsStatic = true
                                    Parameters = [ x; y ]
                                    This = None
                                    Body = b
                                    IsAsync = false
                                    ReturnType = NonGenericType Definitions.Bool
                                } : CodeReader.CSharpMethod
                            | "Equals" ->
                                let isEqualsImpl =
                                    match memdef with
                                    | Member.Override (_, m)  ->
                                        match m.Value.Parameters with
                                        | [ p ] -> p = thisTyp
                                        | _ -> false
                                    | _ ->
                                        // record structs and sealed records: Equals(T) is not virtual, it implements IEquatable<T>
                                        meth.Parameters.Length = 1
                                        && SymbolEqualityComparer.Default.Equals(meth.Parameters[0].Type, cls)
                                let p = CodeReader.CSharpParameter.New ("obj", if isEqualsImpl then thisTyp else NonGenericType Definitions.Obj)
                                let b =
                                    let o = Var p.ParameterId
                                    if isEqualsImpl then
                                        let isObject e = Unary(UnaryOperator.TypeOf, e) ^== Value (String "object")
                                        let getPrototype e = 
                                            Appl(Global [ "Object"; "getPrototypeOf" ], [ e ], Purity.Pure, Some 1)
                                        seq {
                                            Binary(o, BinaryOperator.``!=``, Value Null)
                                            isObject o
                                            getPrototype (Var thisVar) ^=== getPrototype o
                                            for ((_, v), (_, vo)), isArray in Seq.zip (Seq.zip (getAllValues (Var thisVar)) (getAllValues o)) valueTypes do
                                                // like EqualityComparer<T>.Default for each member
                                                if isArray then v ^=== vo else
                                                Call(None, NonGeneric uncheckedMdl, Generic uncheckedEquals [ NonGenericType Definitions.Obj ], [ v; vo ])
                                        } |> Seq.reduce (^&&)
                                        |> Return
                                    else
                                        // `Equals(object)` and `Equals(Base)` call `Equals(R)` with `obj as R` (the typed
                                        // `Equals` checks the prototype, so this is only a type assertion)
                                        eq (Var thisVar) (Coerce(o, NonGenericType Definitions.Obj, thisTyp)) |> Return
                                {
                                    IsStatic = false
                                    Parameters = [ p ]
                                    This = Some thisVar
                                    Body = b
                                    IsAsync = false
                                    ReturnType = NonGenericType Definitions.Bool
                                } : CodeReader.CSharpMethod
                            | "GetHashCode" ->
                                // Hash the members, consistently with Equals above. Hashing `this`
                                // would call back into this GetHashCode and never return.
                                let b =
                                    let values = getAllValues (Var thisVar) |> Seq.map snd |> List.ofSeq
                                    Call(None, NonGeneric uncheckedMdl, Generic uncheckedHash [ NonGenericType Definitions.Obj ], [ NewArray values ]) |> Return
                                {
                                    IsStatic = false
                                    Parameters = []
                                    This = Some thisVar
                                    Body = b
                                    IsAsync = false
                                    ReturnType = NonGenericType Definitions.Int
                                } : CodeReader.CSharpMethod
                            | "<Clone>$" ->
                                makeInline <- true
                                let cloneCtor = 
                                    Hashed {
                                        CtorParameters = [ thisTyp ]
                                    }
                                let b = 
                                    Ctor (NonGeneric def, cloneCtor, [(Var thisVar)]) |> Return
                                {
                                    IsStatic = false
                                    Parameters = []
                                    This = Some thisVar
                                    Body = b
                                    IsAsync = false
                                    ReturnType = thisTyp
                                } : CodeReader.CSharpMethod
                            | ".ctor" when meth.Parameters.Length = 1 && SymbolEqualityComparer.Default.Equals(meth.Parameters[0].Type, cls) ->
                                recordCopyCtor ri
                            | ".ctor" ->                                
                                let baseCall =    
                                    if isStruct then Empty else
                                    match ri.BaseCall, baseCls with
                                    | (bTyp, _, _, _), Some b when bTyp.Entity = Definitions.Obj && b.Entity <> Definitions.Obj ->
                                        // the base list has no arguments
                                        ExprStatement (baseCtor b (ConstructorInfo.Default()) thisVar [])
                                    | (bTyp, bCtor, args, reorder), _ ->
                                        ExprStatement (baseCtor bTyp bCtor thisVar args |> reorder)
                                let b =
                                    storedParameters |> List.map (fun (p, getter) ->
                                        let setter = CodeReader.setterOf (NonGeneric getter)
                                        Call(Some (Var thisVar), NonGeneric def, setter, [Var p.ParameterId])
                                    ) |> Sequential |> ExprStatement
                                let pars = ri.PositionalFields |> List.map fst
                                {
                                    IsStatic = false
                                    Parameters = pars
                                    This = Some thisVar
                                    Body = withPrimaryFieldInits thisVar baseCall b ri |> useDefaultValues pars
                                    IsAsync = false
                                    ReturnType = Unchecked.defaultof<Type>
                                } : CodeReader.CSharpMethod
                            | mname ->
                                failwithf "Not recognized record method: %s" mname    
                        | :? ParameterSyntax as syntax ->
                            makeInline <-
                                match meth.AssociatedSymbol with
                                | :? IPropertySymbol as p -> not (autoProps.HasAccessors p)
                                | _ -> true
                            if meth.Name = "get_EqualityContract" then
                                recordEqualityContract ()
                            else
                            let p =
                                try
                                    syntax
                                    |> RoslynHelpers.ParameterData.FromNode 
                                    |> (cs thisVar model).TransformParameter
                                with _ ->
                                    failwithf "Failed to parse parameter"
                            let name = "<" + p.ParameterId.Name.Value + ">k__BackingField"
                            if meth.Name.StartsWith "get_" then
                                let b =
                                    Return (FieldGet (Some (Var thisVar), NonGeneric def, name))
                                {
                                    IsStatic = false
                                    Parameters = []
                                    This = Some thisVar
                                    Body = b
                                    IsAsync = false
                                    ReturnType = sr.ReadType meth.ReturnType
                                } : CodeReader.CSharpMethod
                            elif meth.Name.StartsWith "set_" then
                                let b =
                                    Return (FieldSet (Some (Var thisVar), NonGeneric def, name, Var p.ParameterId))
                                {
                                    IsStatic = false
                                    Parameters = [ p ]
                                    This = Some thisVar
                                    Body = b
                                    IsAsync = false
                                    ReturnType = VoidType
                                } : CodeReader.CSharpMethod
                            else 
                                failwithf "Not recognized generated method of record"
                        | _ -> failwithf "Not recognized method syntax kind: %A" (syntax.Kind()) 
                    with e ->
                        comp.AddError(None, SourceError(sprintf "Error reading member '%s': %s" meth.Name e.Message))
                        {
                            IsStatic = meth.IsStatic
                            Parameters = []
                            This = if meth.IsStatic then None else Some thisVar
                            Body = Empty
                            IsAsync = false
                            ReturnType = Unchecked.defaultof<Type>
                        } : CodeReader.CSharpMethod   
                else
                    match meth.MethodKind with 
                    | MethodKind.EventAdd ->
                        let args = meth.Parameters |> Seq.map sr.ReadParameter |> List.ofSeq
                        let getEv, setEv =
                            let on = if meth.IsStatic then None else Some (Var thisVar)
                            FieldGet(on, thisType, meth.AssociatedSymbol.Name)
                            , fun x -> FieldSet(on, thisType, meth.AssociatedSymbol.Name, x)
                        let b =
                            JSRuntime.CombineDelegates (NewArray [ getEv; Var args.[0].ParameterId ]) |> setEv    
                        {
                            IsStatic = meth.IsStatic
                            Parameters = args
                            This = if meth.IsStatic then None else Some thisVar
                            Body = ExprStatement b
                            IsAsync = false
                            ReturnType = sr.ReadType meth.ReturnType
                        } : CodeReader.CSharpMethod   
                    | MethodKind.EventRemove ->
                        let args = meth.Parameters |> Seq.map sr.ReadParameter |> List.ofSeq
                        let getEv, setEv =
                            let on = if meth.IsStatic then None else Some (Var thisVar)
                            FieldGet(on, thisType, meth.AssociatedSymbol.Name)
                            , fun x -> FieldSet(on, thisType, meth.AssociatedSymbol.Name, x)
                        let b =
                            Call (None, NonGeneric delegateTy, NonGeneric delRemove, [getEv; Var args.[0].ParameterId]) |> setEv
                        {
                            IsStatic = meth.IsStatic
                            Parameters = args
                            This = if meth.IsStatic then None else Some thisVar
                            Body = ExprStatement b
                            IsAsync = false
                            ReturnType = sr.ReadType meth.ReturnType
                        } : CodeReader.CSharpMethod   
                    | MethodKind.PropertyGet when meth.Name = "get_EqualityContract" && Option.isSome recordInfo ->
                        // reading a field of the same name would call this getter again
                        recordEqualityContract ()
                    | MethodKind.PropertyGet ->
                        // implicit property get inside positional records
                        let propSymbol = meth.AssociatedSymbol;
                        let b = Return (FieldGet (Some (Var thisVar), NonGeneric def, propSymbol.Name))
                        {
                            IsStatic = meth.IsStatic
                            Parameters = []
                            This = if meth.IsStatic then None else Some thisVar
                            Body = b
                            IsAsync = false
                            ReturnType = sr.ReadType meth.ReturnType
                        } : CodeReader.CSharpMethod   
                    | MethodKind.Constructor
                    | MethodKind.StaticConstructor ->
                        // implicit constructor
                        if unionDeclaration && meth.MethodKind = MethodKind.Constructor then
                            let parameters = sr.ReadParameters meth
                            let value =
                                match parameters with
                                | [ p ] -> Var p.ParameterId
                                | [] -> Value Null
                                | _ -> failwith "Unexpected generated union constructor"
                            {
                                IsStatic = false
                                Parameters = parameters
                                This = Some thisVar
                                Body = ExprStatement(FieldSet(Some (Var thisVar), thisType, (unionBackingField()).Name, value))
                                IsAsync = false
                                ReturnType = Unchecked.defaultof<Type>
                            } : CodeReader.CSharpMethod
                        else
                        match recordInfo with
                        | Some ri when meth.Parameters.Length = 1 && SymbolEqualityComparer.Default.Equals(meth.Parameters[0].Type, cls) ->
                            recordCopyCtor ri
                        | _ ->
                            // the parameterless constructor of a record without a parameter list, or of a record struct:
                            // field initializers only, like a class
                            let b = 
                                if meth.IsStatic then
                                    match staticInit with
                                    | Some si -> si
                                    | _ -> Empty
                                else
                                    let c =
                                        match baseCls with
                                        //| Some bTyp when bTyp.Entity.Value.FullName = "System.Exception" ->
                                        //    ExprStatement (Sequential [ ChainedCtor(true, None, bTyp, ConstructorInfo.Default(), []); restorePrototype ])
                                        | Some bTyp ->
                                            ExprStatement <| ChainedCtor(true, bTyp, ConstructorInfo.Default(), [])
                                        | _ -> Empty
                                    // `default` of a positional record struct: its properties are zero, not undefined
                                    let positionalDefaults =
                                        match recordInfo with
                                        | Some _ when isStruct ->
                                            storedParameters |> List.map (fun (p, getter) ->
                                                let setter = CodeReader.setterOf (NonGeneric getter)
                                                Call(Some (Var thisVar), NonGeneric def, setter, [ DefaultValueOf p.Type ]) |> ExprStatement
                                            )
                                        | _ -> []
                                    withFieldInits thisVar (CombineStatements (c :: positionalDefaults))

                            {
                                IsStatic = meth.IsStatic
                                Parameters = []
                                This = if meth.IsStatic then None else Some thisVar
                                Body = b
                                IsAsync = false
                                ReturnType = Unchecked.defaultof<Type>
                            } : CodeReader.CSharpMethod
                    | k -> failwithf "Unexpected method kind: %s" (System.Enum.GetName(typeof<MethodKind>, k))
                    
            /// TypeScript type from a WebSharper.Type attribute on a parameter, the return value or the method
            let tsTypeAttribute (attrs: seq<AttributeData>) =
                attrs |> Seq.tryPick (fun a ->
                    if not (isNull a.AttributeClass) && a.AttributeClass.ToDisplayString() = "WebSharper.TypeAttribute" then
                        match Seq.tryHead a.ConstructorArguments with
                        | Some arg when (arg.Value :? string) ->
                            let gs =
                                Seq.append (CodeReader.allTypeParameters meth.ContainingType) meth.TypeParameters
                                |> Seq.map (fun p -> p.Name) |> List.ofSeq
                            try Some (TSType.ParseWith (fun n -> List.tryFindIndex ((=) n) gs) (arg.Value :?> string))
                            with e ->
                                error ("Error parsing TypeScript type of Type attribute: " + e.Message)
                                None
                        | _ -> None
                    else None
                )

            let getBody isInline =
                if meth.IsAbstract then Undefined else
                let parsed = getParsed()
                let args =
                    parsed.Parameters |> List.map (fun p ->
                        // generated members have parameters without a symbol
                        if isNull p.Symbol then p.ParameterId else
                        match tsTypeAttribute (p.Symbol.GetAttributes()) with
                        | Some t when not (isInline || makeInline) -> p.ParameterId.WithType(Some (TSType t))
                        | _ -> p.ParameterId
                    )
                let returnType =
                    if obj.ReferenceEquals(parsed.ReturnType, Unchecked.defaultof<_>) then None
                    else
                        match tsTypeAttribute (Seq.append (meth.GetReturnTypeAttributes()) (meth.GetAttributes())) with
                        | Some t when parsed.ReturnType <> VoidType && not (isInline || makeInline) -> Some (TSType t)
                        // `return ref x` returns the reference object, which the caller reads
                        | _ when meth.ReturnsByRef || meth.ReturnsByRefReadonly -> Some (ByRefType parsed.ReturnType)
                        | _ -> Some parsed.ReturnType
                if isInline || makeInline then
                    match parsed.Body with
                    | IgnoreSourcePos.Return e ->
                        let allVars = Option.toList parsed.This @ args
                        makeExprInline allVars e
                    | IgnoreSourcePos.ExprStatement e ->
                        let allVars = Option.toList parsed.This @ args
                        makeExprInline allVars (Void(e))
                    | _ ->
                        // `this` is a variable around the function, not its own `this` or an argument
                        let b = Function(args, None, returnType, parsed.Body)
                        let argVars = args |> List.map (fun i -> i.Clone())
                        makeExprInline (Option.toList parsed.This @ argVars) (Appl (b, argVars |> List.map Var, NonPure, None))
                else
                    if isInterface then
                        Function(parsed.This.Value :: args, None, returnType, parsed.Body)
                    else
                        Function(args, parsed.This, returnType, parsed.Body)

            let getVars() =
                // TODO: do not parse method body
                let parsed = getParsed()
                parsed.Parameters |> List.map (fun p -> p.ParameterId)

            let getImport() =
                mAnnot.Import |> Option.map comp.JSImport

            match memdef with
            | Member.Method (_, mdef) 
            | Member.Override (_, mdef) 
            | Member.Implementation (_, mdef) ->
                let getKind() =
                    match memdef with
                    | Member.Method (isInstance , _) ->
                        if isInstance then N.Instance else N.Static  
                    | Member.Override (t, _) -> N.Override t 
                    | Member.Implementation (t, _) -> N.Implementation t
                    | _ -> failwith "impossible"
                let getInlineKind() =
                    match memdef with
                    | Member.Implementation (t, _) -> N.InlineImplementation t
                    | _ -> nrInline
                let jsMethod isInline =
                    let b = getBody isInline
                    let isInline = isInline || makeInline
                    match memdef with
                    | Member.Override (td, _) when not isInline && td = def ->
                        if isInterface then
                            addMethod None { mAnnot with Name = None } (getDefImpl mdef) N.Static false b
                            // the default implementation, called by the classes implementing the interface
                            nonPublic[MethodId (getDefImpl mdef)] <- Modifiers.Private
                        else
                            // virtual methods are split to abstract and override
                            addMethod None mAnnot mdef (N.Abstract) true Undefined
                            addMethod (Some (meth, memdef)) { mAnnot with Name = None } mdef (N.Override def) false b
                    | Member.Override (td, _) when not isInline ->
                        addMethod (Some (meth, memdef)) mAnnot mdef (if isInline then nrInline else getKind()) false b
                        // check for overrides with covariant return types, add redirect if needed
                        let implMDef = sr.ReadMemberImpl meth
                        if implMDef <> mdef then
                            let holes = List.init mdef.Value.Parameters.Length (fun i -> Hole (i + 1))
                            Call(Some (Hole 0), NonGeneric def, NonGeneric mdef, holes)
                            |> addMethod None A.MemberAnnotation.BasicInlineJavaScript implMDef nrInline false
                    | _ ->
                        if not isInterface then
                            addMethod (Some (meth, memdef)) mAnnot mdef (if isInline then getInlineKind() else getKind()) false b
                let checkNotAbstract() =
                    if meth.IsAbstract then
                        error "Abstract methods cannot be marked with Inline, Macro or Constant attributes."
                    else
                        match memdef with
                        | Member.Override (bTyp, _) -> 
                            if not (bTyp = Definitions.Obj || bTyp = Definitions.ValueType) then
                                error "Override methods cannot be marked with Inline, Macro or Constant attributes."
                        | Member.Implementation _ ->
                            error "Interface implementation methods cannot be marked with Inline, Macro or Constant attributes."
                        | _ -> ()
                match kind with
                | A.MemberKind.NoFallback ->
                    checkNotAbstract()
                    addMethod (Some (meth, memdef)) mAnnot mdef N.NoFallback true Undefined
                | A.MemberKind.Inline (js, ta, dollarVars) ->
                    checkNotAbstract() 
                    try
                        let thisVar = if getKind() = N.Static then None else Some (Id.NewThis())
                        let parsed = WebSharper.Compiler.Recognize.createInline comp.MutableExternals thisVar (getVars()) mAnnot.Pure (getImport()) dollarVars comp.AssemblyName (Seq.append (CodeReader.allTypeParameters meth.ContainingType) meth.TypeParameters |> Seq.map (fun p -> p.Name) |> List.ofSeq) js
                        List.iter warn parsed.Warnings
                        addMethod (Some (meth, memdef)) mAnnot mdef (N.Inline ta) true parsed.Expr
                    with e ->
                        error ("Error parsing inline JavaScript: " + e.Message)
                | A.MemberKind.Constant c ->
                    checkNotAbstract() 
                    addMethod (Some (meth, memdef)) mAnnot mdef nrInline true (Value c)                        
                | A.MemberKind.Direct (js, dollarVars) ->
                    try
                        let thisVar = if getKind() = N.Static then None else Some (Id.NewThis())
                        let parsed = WebSharper.Compiler.Recognize.parseDirect comp.MutableExternals thisVar (getVars()) dollarVars comp.AssemblyName (Seq.append (CodeReader.allTypeParameters meth.ContainingType) meth.TypeParameters |> Seq.map (fun p -> p.Name) |> List.ofSeq) js
                        List.iter warn parsed.Warnings
                        addMethod (Some (meth, memdef)) mAnnot mdef (getKind()) true parsed.Expr
                    with e ->
                        error ("Error parsing direct JavaScript: " + e.Message)
                | A.MemberKind.JavaScript ->
                    jsMethod false
                | A.MemberKind.InlineJavaScript ->
                    checkNotAbstract()
                    jsMethod true
                // TODO: optional properties
                | A.MemberKind.OptionalField ->
                    let mN = mdef.Value.MethodName
                    if mN.StartsWith "get_" then
                        let i = JSRuntime.GetOptionalOfType mdef.Value.ReturnType (ItemGet(Hole 0, Value (String mN.[4..]), Pure))
                        addMethod (Some (meth, memdef)) mAnnot mdef nrInline true i
                    elif mN.StartsWith "set_" then  
                        let i = JSRuntime.SetOptional (Hole 0) (Value (String mN.[4..])) (Hole 1)
                        addMethod (Some (meth, memdef)) mAnnot mdef nrInline true i
                    else error "OptionalField attribute not on property"
                | A.MemberKind.Generated _ ->
                    addMethod (Some (meth, memdef)) mAnnot mdef (getKind()) false (getBody false)
                | A.MemberKind.AttributeConflict m -> error m
                | A.MemberKind.Remote (rp, p) -> 
                    let remotingKind =
                        match mdef.Value.ReturnType with
                        | VoidType -> RemoteSend
                        | ConcreteType { Entity = e } when e = Definitions.Async -> RemoteAsync
                        | ConcreteType { Entity = e } when e = Definitions.Task || e = Definitions.Task1 -> RemoteTask
                        | _ -> RemoteSync // TODO: warning
                    let path = comp.GetRemotePath(p, def, mdef.Value.MethodName)
                    // the stub's parameters keep the method's names (TypeScript declarations, debugging)
                    let pars = sr.ReadParameters meth
                    let vars = pars |> List.map (fun p -> p.ParameterId)
                    // callers leave out optional arguments, the stub sets their default values before the call
                    let setDefaults =
                        match pars |> List.choose (fun p -> p.DefaultValue |> Option.map (fun v -> p.ParameterId, v)) with
                        | [] -> Undefined
                        | defValues -> Sequential [ for i, v in defValues -> VarSet(i, Conditional (Var i ^=== Undefined, v, Var i)) ]
                    addMethod (Some (meth, memdef)) mAnnot mdef (N.Remote(remotingKind, path, vars, sourcePos(), rp, None, None)) false setDefaults
                | A.MemberKind.Stub -> failwith "should be handled previously"
                if mAnnot.IsEntryPoint then
                    let ep = ExprStatement <| Call(None, thisType, NonGeneric mdef, [])
                    match memdef with
                    | Member.Method (false, mdef) when List.isEmpty mdef.Value.Parameters ->
                        let ep = ExprStatement <| Call(None, NonGeneric def, NonGeneric mdef, [])
                        if comp.HasGraph then
                            comp.Graph.AddEdge(EntryPointNode, MethodNode (def, mdef))
                        comp.SetEntryPoint(ep)
                    | _ ->
                        error "The SPAEntryPoint must be a static method with no arguments"
                if annot.IsJavaScript then
                    match implicitImplementations.TryFind meth with
                    | Some impls ->
                        for intf, imeth in impls do
                            let idef = sr.ReadNamedTypeDefinition intf
                            let vars = mdef.Value.Parameters |> List.map (fun _ -> Id.New())
                            let imdef = sr.ReadMethod imeth 
                            // TODO : correct generics
                            let thisVar = Id.NewThis()
                            let call = Call(Some (Var thisVar), thisType, NonGeneric mdef, vars |> List.map Var)
                            Function(vars, Some thisVar, None, if imdef.Value.ReturnType = VoidType then ExprStatement call else Return call)
                            |> addMethod (Some (meth, memdef)) A.MemberAnnotation.BasicJavaScript imdef (N.Implementation idef) false
                        implicitImplementations.Remove(meth) |> ignore
                    | _ -> ()
            | Member.Constructor cdef ->
                let jsCtor isInline =   
                    if isInline then 
                        addConstructor (Some (meth, memdef)) mAnnot cdef nrInline false (getBody true)
                    else
                        addConstructor (Some (meth, memdef)) mAnnot cdef N.Constructor false (getBody false)
                match kind with
                | A.MemberKind.NoFallback ->
                    addConstructor (Some (meth, memdef)) mAnnot cdef N.NoFallback true Undefined
                | A.MemberKind.Inline (js, ta, dollarVars) ->
                    try
                        let parsed = WebSharper.Compiler.Recognize.createInline comp.MutableExternals None (getVars()) mAnnot.Pure (getImport()) dollarVars comp.AssemblyName (Seq.append (CodeReader.allTypeParameters meth.ContainingType) meth.TypeParameters |> Seq.map (fun p -> p.Name) |> List.ofSeq) js
                        List.iter warn parsed.Warnings
                        addConstructor (Some (meth, memdef)) mAnnot cdef (N.Inline ta) true parsed.Expr 
                    with e ->
                        error ("Error parsing inline JavaScript: " + e.Message)
                | A.MemberKind.Direct (js, dollarVars) ->
                    try
                        let parsed = WebSharper.Compiler.Recognize.parseDirect comp.MutableExternals None (getVars()) dollarVars comp.AssemblyName (Seq.append (CodeReader.allTypeParameters meth.ContainingType) meth.TypeParameters |> Seq.map (fun p -> p.Name) |> List.ofSeq) js
                        List.iter warn parsed.Warnings
                        addConstructor (Some (meth, memdef)) mAnnot cdef N.Static true parsed.Expr 
                    with e ->
                        error ("Error parsing direct JavaScript: " + e.Message)
                | A.MemberKind.JavaScript -> jsCtor false
                | A.MemberKind.InlineJavaScript -> jsCtor true
                | A.MemberKind.Generated _ ->
                    addConstructor (Some (meth, memdef)) mAnnot cdef N.Static false Undefined
                | A.MemberKind.AttributeConflict m -> error m
                | A.MemberKind.Remote _ -> failwith "a constructor should not be marked Remote"
                | A.MemberKind.Stub -> failwith "should be handled previously"
                | A.MemberKind.OptionalField
                | A.MemberKind.Constant _ -> failwith "attribute not allowed on constructors"
            | Member.StaticConstructor ->
                let body =
                    match getBody false with
                    | Function([], _, _, body) -> body
                    | _ -> failwithf "static constructor should be a function"
                clsMembers.Add (NotResolvedMember.StaticConstructor body)
        | _ -> 
            if decls.Length > 0 then
                let syntax = decls.[0].GetSyntax()
                let model = rcomp.GetSemanticModel(syntax.SyntaxTree, false)
                let env = CodeReader.Environment.New(model, comp, sr, None, None)
                CodeReader.scanExpression env syntax
    
    match staticInit with
    | Some si when not (clsMembers |> Seq.exists (function NotResolvedMember.StaticConstructor _ -> true | _ -> false)) ->
        clsMembers.Add (NotResolvedMember.StaticConstructor si)  
    | _ -> ()
    
    let fieldsAndEvents =
        members |> Seq.filter (function :? IFieldSymbol | :? IEventSymbol -> true | _ -> false) |> Seq.indexed |> Array.ofSeq   

    for i, f in fieldsAndEvents |> Seq.filter (fun (_, f) -> f :? IFieldSymbol) do
        let f = f :?> IFieldSymbol
        //if not cls.IsRecord && recordInfo |> Option.isSome then
        //    failwith $"IsImplicitlyDeclared={f.IsImplicitlyDeclared}, Name={f.Name}"
        let isImplicitParameterField = 
            f.IsImplicitlyDeclared && not cls.IsRecord && (storedParameters |> List.exists (fun (pf, _) -> "<" + pf.Symbol.Name + ">P" = f.Name))
        if isImplicitParameterField then
            let fname = f.Name.TrimStart('<').TrimEnd('P').TrimEnd('>')
            let ftype = sr.ReadType f.Type
            let nr =
                {
                    StrongName = Some fname
                    IsStatic = false
                    IsOptional = false
                    IsReadonly = false
                    NameHint = None
                    Overrides = None
                    FieldType = ftype 
                    Order = i
                }
            addAccess (FieldId f.Name) Accessibility.Private
            clsMembers.Add(NotResolvedMember.Field (f.Name, nr))
            let setM =
                Method {
                    MethodName = "set_" + fname
                    Parameters = [ ftype ]
                    ReturnType = VoidType
                    Generics = 0
                }
            let setNR =
                {
                    Kind = N.Inline false
                    StrongName = None
                    Generics = []
                    Macros = []
                    Generator = None
                    Compiled = false 
                    Pure = false
                    Body = FieldSet(Some (Hole 0), thisType, f.Name, Hole 1)
                    Requires = []
                    FuncArgs = None
                    Args = []
                    Warn = None
                    JavaScriptOptions = JavaScriptOptions.None
                }
            clsMembers.Add(NotResolvedMember.Method (setM, setNR))
        else
            let backingForProp =
                match f.AssociatedSymbol with
                | :? IPropertySymbol as p -> Some p
                | _ -> None
            let attrs =
                match backingForProp with
                | Some p -> p.GetAttributes() 
                | _ -> f.GetAttributes() 
        
            let mAnnot = sr.AttributeReader.GetMemberAnnot(annot, attrs)
            match mAnnot.Kind with
            | Some k ->
                let jsName, nameHint, overrides =
                    match backingForProp with
                    | Some p ->
                        let n = mAnnot.Name |> Option.defaultValue p.Name
                        if p.IsStatic then Some n, None, None
                        // the client-side JSON serializer relies on this name
                        elif autoProps.HasAccessors p then None, Some (n + "$field"), None
                        elif p.IsOverride then None, Some n, autoProps.GetOverridden p
                        elif Option.isNone mAnnot.Name && autoProps.IsHiding p then None, Some n, None
                        else Some n, None, None
                    | None -> mAnnot.Name, None, None
                let nr =
                    {
                        StrongName = jsName
                        IsStatic = f.IsStatic
                        IsOptional = k = A.MemberKind.OptionalField 
                        IsReadonly = f.IsReadOnly
                        NameHint = nameHint
                        Overrides = overrides
                        FieldType = sr.ReadType f.Type 
                        Order = i
                    }
                // the backing field of an auto-property has the accessibility of the property
                addAccess (FieldId f.Name) (match backingForProp with Some p -> p.DeclaredAccessibility | _ -> f.DeclaredAccessibility)
                clsMembers.Add (NotResolvedMember.Field (f.Name, nr))    
            | _ -> ()
    
    for i, f in fieldsAndEvents |> Seq.filter (fun (_, f) -> f :? IEventSymbol) do
        let f = f :?> IEventSymbol
        let mAnnot = sr.AttributeReader.GetMemberAnnot(annot, f.GetAttributes())
        let nr =
            {
                StrongName = mAnnot.Name
                IsStatic = f.IsStatic
                IsOptional = false
                IsReadonly = false
                NameHint = None
                Overrides = None
                FieldType = sr.ReadType f.Type 
                Order = i
            }
        addAccess (FieldId f.Name) f.DeclaredAccessibility
        clsMembers.Add (NotResolvedMember.Field (f.Name, nr))    

    if annot.IsJavaScript then
        for KeyValue(meth, impls) in implicitImplementations do
            let mdef = sr.ReadMethod meth
            for intf, imeth in impls do
                let idef = sr.ReadNamedTypeDefinition intf
                if idef.Value.FullName <> "System.IEquatable`1" then // skipping System.IEquatable for C# records for now
                    let vars = mdef.Value.Parameters |> List.map (fun _ -> Id.New())
                    let imdef = sr.ReadMethod imeth
                    let ret = imdef.Value.ReturnType
                    let thisVar = Id.NewThis()
                    let implType, implMeth =
                        if meth.ContainingType.TypeKind = TypeKind.Interface then
                            // default implementation in the interface
                            NonGeneric idef, NonGeneric (getDefImpl mdef)
                        else
                            // a member inherited from a base class, or an abstract member that a subclass overrides
                            let target = match meth.OverriddenMethod with null -> meth | o -> o
                            let methodGenerics =
                                let classGenerics = Seq.length (CodeReader.allTypeParameters cls)
                                List.init mdef.Value.Generics (fun i -> TypeParameter (classGenerics + i))
                            sr.ReadNamedType target.ContainingType, Generic (sr.ReadMethod target) methodGenerics
                    let call = Call(Some (Var thisVar), implType, implMeth, vars |> List.map Var)
                    Function(vars, Some thisVar, Some ret, if ret = VoidType then ExprStatement call else Return call)
                    |> addMethod None A.MemberAnnotation.BasicJavaScript imdef (N.Implementation idef) false

    if isInterface then
        clsMembers |> Array.ofSeq |> Array.iter (fun m ->
            match m with
            | NotResolvedMember.Method (mem, {Kind = NotResolvedMemberKind.Abstract; StrongName = sn }) ->
                clsMembers.Remove(m) |> ignore
            | _ -> () 
        ) 

    //if isRecord then
    //    let getter = sr.ReadMethod p.GetMethod
    //    let setter = CodeReader.setterOf (NonGeneric getter)
    //    let v = Id.New()
    //    let body = Lambda([ v ], FieldSet(Some This, NonGeneric def, p.Name, Var v))
    //    addMethod None pAnnot setter.Entity N.Inline false body

    if not annot.IsJavaScript && clsMembers.Count = 0 && annot.Macros.IsEmpty then None else

    if isStruct then
        comp.AddCustomType(def, StructInfo)

    let strongName =
        annot.Name |> Option.map (fun n ->
            if n.StartsWith "." then n.TrimStart('.') else
            if n.Contains "." then n else 
                let origName = thisDef.Value.FullName
                origName.[.. origName.LastIndexOf '.'] + n
        )   

    // initializers of static fields too
    if clsMembers |> Seq.exists (function NotResolvedMember.StaticConstructor _ -> true | _ -> false) then
        hasNonStubMember <- true

    let ckind = 
        if annot.IsStub || (hasStubMember && not hasNonStubMember)
        then NotResolvedClassKind.Stub
        elif cls.IsStatic then NotResolvedClassKind.Static
        elif (annot.IsJavaScript && cls.IsAbstract && not isInterface) || (annot.Prototype = Some true)
        then NotResolvedClassKind.WithPrototype
        else NotResolvedClassKind.Class
    
    Some (
        def,
        {
            StrongName = strongName
            BaseClass = baseCls
            Implements = implements
            Generics = getConstraints (CodeReader.allTypeParameters cls) sr
            Requires = annot.Requires
            Members = List.ofSeq clsMembers
            Kind = ckind
            IsProxy = Option.isSome annot.ProxyOf
            Macros = annot.Macros
            ForceNoPrototype = (annot.Prototype = Some false)
            ForceAddress = false
            Type = annot.Type
            SourcePos = CodeReader.getSourcePosOfSyntaxReference cls.DeclaringSyntaxReferences.[0]
            NonPublic = nonPublic
        }
    )

let transformAssembly (logger: LoggerBase) (comp : Compilation) (config: WsConfig) (rcomp: CSharpCompilation) =   
    let assembly = rcomp.Assembly

    let sr = CodeReader.SymbolReader(comp)

    let mutable asmAnnot = 
        sr.AttributeReader.GetAssemblyAnnot(assembly.GetAttributes())

    match config.JavaScriptScope with
    | JSDefault -> ()
    | JSAssembly -> asmAnnot <- { asmAnnot with IsJavaScript = true }
    | JSFilesOrTypes a -> asmAnnot <- { asmAnnot with JavaScriptTypesAndFiles = List.ofArray a @ asmAnnot.JavaScriptTypesAndFiles }

    match config.ProjectType with
    | Some Proxy -> asmAnnot <- { asmAnnot with IsJavaScript = true }
    | _ ->  ()

    for jsExport in config.JavaScriptExport do
        comp.AddJavaScriptExport jsExport
        match jsExport with
        | ExportCurrentAssembly -> asmAnnot <- { asmAnnot with IsJavaScript = true; IsJavaScriptExport = true }
        | ExportByName n -> asmAnnot <- { asmAnnot with JavaScriptTypesAndFiles = n :: asmAnnot.JavaScriptTypesAndFiles; JavaScriptExportTypesFilesAndAssemblies = n :: asmAnnot.JavaScriptExportTypesFilesAndAssemblies }
        | _ -> ()

    if config.StubInterfaces then
        asmAnnot <- { asmAnnot with StubInterfaces = true } 

    match config.RemotingProvider with
    | Some rp ->
        let s = rp.Split(',')
        if s.Length = 2 then
            let td =
                TypeDefinition {
                    Assembly = s[1].Trim()
                    FullName = s[0].Trim()
                }
            asmAnnot <- { asmAnnot with RemotingProvider = Some (td, None) } 
        else
            comp.AddError(None, SourceError $"Invalid value for \"remotingProvider\" setting, expecting \"TypeName,AssemblyName\"")
    | None -> ()

    let rootTypeAnnot = asmAnnot.RootTypeAnnot

    comp.AssemblyName <- assembly.Name
    comp.ProxyTargetName <- config.ProxyTargetName
    comp.AssemblyRequires <- asmAnnot.Requires
    comp.SiteletDefinition <- asmAnnot.SiteletDefinition

    if asmAnnot.IsJavaScriptExport then
        comp.AddJavaScriptExport ExportCurrentAssembly
    for s in asmAnnot.JavaScriptExportTypesFilesAndAssemblies do
        comp.AddJavaScriptExport (ExportByName s)

    comp.CustomTypesReflector <- A.reflectCustomType

    let lookupTypeDefinition (typ: TypeDefinition) =
        rcomp.GetTypeByMetadataName(typ.Value.FullName) |> Option.ofObj

    let readAttribute (a: AttributeData) =
        let fixTypeValue (o: obj) =
            match o with
            | :? ITypeSymbol as t -> box (sr.ReadType t)
            | _ -> o
        sr.ReadNamedTypeDefinition a.AttributeClass,
        a.ConstructorArguments |> Seq.map (CodeReader.getTypedConstantValue >> fixTypeValue >> ParameterObject.OfObj) |> Array.ofSeq

    let lookupTypeAttributes (typ: TypeDefinition) =
        lookupTypeDefinition typ |> Option.map (fun s ->
            s.GetAttributes() |> Seq.map readAttribute |> List.ofSeq
        )

    let lookupFieldAttributes (typ: TypeDefinition) (field: string) =
        lookupTypeDefinition typ |> Option.bind (fun s ->
            match s.GetMembers(field).OfType<IFieldSymbol>() |> List.ofSeq with
            | [ f ] ->
                let propertyAttributes =
                    match f.AssociatedSymbol with
                    | null -> Seq.empty
                    | p -> p.GetAttributes() |> Seq.cast<AttributeData>
                Some (Seq.append (f.GetAttributes()) propertyAttributes |> Seq.map readAttribute |> List.ofSeq)
            | _ -> None
        )

    let lookupMethodAttributes (typ: TypeDefinition) (meth: Method) =
        lookupTypeDefinition typ |> Option.bind (fun s -> 
            s.GetMembers(meth.Value.MethodName).OfType<IMethodSymbol>()
            |> Seq.tryFind (fun m ->
                match sr.ReadMember m with
                | Member.Method (_, m)
                | Member.Override (_, m)
                | Member.Implementation (_, m) when m = meth -> true
                | _ -> false
            )
            |> Option.map (fun m ->
                m.GetAttributes() |> Seq.map readAttribute |> List.ofSeq
            ) 
        )

    let lookupConstructorAttributes (typ: TypeDefinition) (ctor: Constructor) =
        lookupTypeDefinition typ |> Option.bind (fun s -> 
            s.GetMembers(".ctor").OfType<IMethodSymbol>()
            |> Seq.tryFind (fun m -> 
                match sr.ReadMember m with
                | Member.Constructor c when c = ctor -> true
                | _ -> false
            ) 
            |> Option.map (fun m ->
                m.GetAttributes() |> Seq.map readAttribute |> List.ofSeq
            ) 
        )

    comp.LookupTypeAttributes <- lookupTypeAttributes
    comp.LookupIsValueType <- fun typ -> lookupTypeDefinition typ |> Option.exists (fun s -> s.IsValueType)
    comp.LookupFieldAttributes <- lookupFieldAttributes 
    comp.LookupMethodAttributes <- lookupMethodAttributes
    comp.LookupConstructorAttributes <- lookupConstructorAttributes

    let allTypes = 
        getAllTypeMembers sr rootTypeAnnot assembly.GlobalNamespace
        |> Array.ofSeq

    // register all proxies for signature redirection
    for TypeWithAnnotation(_, def, annot) in allTypes do
        match annot.ProxyOf with
        | Some p -> comp.AddProxy(def, p, annot.IsProxyInteral)
        | _ -> ()

    let autoProps = AutoProperties(sr, comp, allTypes |> Seq.map (fun (TypeWithAnnotation(t, _, _)) -> t))
    sr.IsFieldProperty <- autoProps.IsField

    for TypeWithAnnotation(t, d, a) in allTypes do
        match t.TypeKind with
        | TypeKind.Interface ->
            let intf, isNotWSInterface = transformInterface sr a t 
            intf |> Option.iter comp.AddInterface
            transformClass rcomp sr comp autoProps d isNotWSInterface a t |> Option.iter comp.AddClass
        | TypeKind.Struct | TypeKind.Class ->
            transformClass rcomp sr comp autoProps d false a t |> Option.iter comp.AddClass
        | _ -> ()
    
    logger.TimedStage "Parsing with Rosyln"

    comp.Resolve()

    logger.TimedStage "Resolving names"

    comp

