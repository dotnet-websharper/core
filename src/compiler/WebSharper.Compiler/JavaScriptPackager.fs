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

// Creates single .js files from WebSharper.Core.Metadata.Info
// (possibly filtered by code path analysis) 
module WebSharper.Compiler.JavaScriptPackager

open System.Collections.Generic

open WebSharper.Core
open WebSharper.Core.AST
module M = WebSharper.Core.Metadata
module I = IgnoreSourcePos 
type O = WebSharper.Core.JavaScript.Output

type ThisTransformer() =
    inherit Transformer()

    let mutable thisVars = [] : list<option<Id> * ref<bool>>

    override this.TransformFunction(args, thisVar, typ, body) =
        match thisVar with 
        | None -> base.TransformFunction(args, thisVar, typ, body)
        | Some t ->
            thisVars <- (thisVar, ref false) :: thisVars
            let trBody = base.TransformStatement(body)
            let res =
                match thisVars.Head with
                | _, captured when captured.Value ->
                    let trBody = Block [ VarDeclaration(t, JSThis); trBody ]
                    Function(args, thisVar, typ, trBody)    
                | _ ->
                    Function(args, thisVar, typ, trBody)    
            thisVars <- thisVars.Tail
            res

    override this.TransformFuncDeclaration(id, args, thisVar, body, ty) =
        thisVars <- (thisVar, ref false) :: thisVars
        let trBody = base.TransformStatement(body)
        let res =
            match thisVars.Head with
            | Some t, captured when captured.Value ->
                let trBody = Block [ VarDeclaration(t, JSThis); trBody ]
                FuncDeclaration(id, args, thisVar, trBody, ty)
            | _ ->
                FuncDeclaration(id, args, thisVar, trBody, ty)
        thisVars <- thisVars.Tail
        res

    override this.TransformClassMethod(i, n, args, thisVar, body, s) =
        thisVars <- (thisVar, ref false) :: thisVars
        let trBody = 
            match body with
            | Some b -> Some (base.TransformStatement(b))
            | _ -> None
        let res =
            match thisVars.Head with
            | Some t, captured when captured.Value ->
                let trBody = trBody |> Option.map (fun b -> Block [ VarDeclaration(t, JSThis); b ])
                ClassMethod(i, n, args, thisVar, trBody, s)
            | _ ->
                ClassMethod(i, n, args, thisVar, trBody, s)
        thisVars <- thisVars.Tail
        res

    override this.TransformClassConstructor(args, thisVar, body, s, m) =
        thisVars <- (thisVar, ref false) :: thisVars
        let trBody = 
            match body with
            | Some b -> Some (base.TransformStatement(b))
            | _ -> None
        let res =
            match thisVars.Head with
            | Some t, captured when captured.Value ->
                let trBody = trBody |> Option.map (fun b -> Block [ VarDeclaration(t, JSThis); b ])
                ClassConstructor(args, thisVar, trBody, s, m)
            | _ ->
                ClassConstructor(args, thisVar, trBody, s, m)
        thisVars <- thisVars.Tail
        res

    // these have their own `this` too, which is never a variable
    override this.TransformClassProperty(i, n, t, v) =
        thisVars <- (None, ref false) :: thisVars
        let res = base.TransformClassProperty(i, n, t, v)
        thisVars <- thisVars.Tail
        res

    override this.TransformClassStatic(s) =
        thisVars <- (None, ref false) :: thisVars
        let res = base.TransformClassStatic(s)
        thisVars <- thisVars.Tail
        res

    override this.TransformVar(id) =
        match thisVars with
        | (Some t, _) :: _ when t = id -> JSThis
        | _ :: rest ->
            match rest |> List.tryPick (function (Some t, captured) when t = id -> Some captured | _ -> None) with
            | Some captured ->
                captured.Value <- true
            | _ -> ()
            Var id
        | _ -> Var id

type LazyClassTransformer(needsLazy) =
    inherit Transformer()

    override this.TransformLazyClass(withoutLazy, withLazy) = 
        if needsLazy then
            withLazy
        else
            withoutLazy

    override this.TransformImport(defaultImport, fullImport, namedImports, fromModule) =
        if needsLazy || (fromModule <> "../WebSharper.Core.JavaScript/Runtime.js" && fromModule <> "./Runtime.js") then
            Import(defaultImport, fullImport, namedImports, fromModule)
        else
            let namedImportsWithoutLazy =
                namedImports |> List.filter (fun (n, _) -> n <> "Lazy" && n <> "Force")
            if List.isEmpty namedImportsWithoutLazy && Option.isNone defaultImport then
                Empty
            else
                Import(defaultImport, fullImport, namedImportsWithoutLazy, fromModule)

type EntryPointStyle =
    | OptionalEntryPoint
    | RequiredEntryPoint
    /// inBundleOutput: written to the workers folder of a Bundle or BundleOnly project's output
    | WorkerBundle of inBundleOutput: bool
    | LibraryBundle
    | SiteletBundle of IDictionary<TypeDefinition, ISet<Method>>

type PackageContent =
    | SingleType of TypeDefinition
    | Bundle of TypeDefinition [] * EntryPointStyle * Statement option

type PackageTypeResults =
    {
        Statements: Statement list
        BundleExports: Dictionary<Address, Id>
        Imports: seq<AST.CodeResource>
        BaseClass: option<TypeDefinition> 
        HasStaticConstructor: bool
    }

/// `factories`: static factory methods for the constructors that take a tag (classes with several constructors), the
/// API of such constructors for TypeScript. In the JavaScript output only when TypeScript declarations are written too.
/// `untrimmed`: has the default implementations of all interface methods, also those that nothing calls in a bundle.
let packageTypeWith (factories: bool) (output: O) (untrimmed: M.Info) (refMeta: M.Info) (current: M.Info) asmName flattened (content: PackageContent) =
    let imports = Dictionary<AST.CodeResource, Dictionary<string, Id>>()
    // modules generated for .NET types: they sit next to the importing module, not among the resources under Content/
    let generatedModules = HashSet<AST.CodeResource>()
    let jsUsed = HashSet<string>()
    let declarations = ResizeArray<Statement>()
    let addresses = Dictionary<Address, Expression>()
    let statements = ResizeArray<Statement>()

    let classRes = Dictionary<TypeDefinition, Address * Id * Id>()
    let currentScope = HashSet<CodeResource>()
        
    let allClasses = MergedDictionary(refMeta.Classes, current.Classes)
    let allInterfaces = MergedDictionary(refMeta.Interfaces, current.Interfaces)

    let isSingleType =
        match content with
        | SingleType _ -> true
        | Bundle _ -> false

    // in a bundle, the named types (union type aliases and case interfaces) of the modules it contains, by the
    // variable of their references and of their declarations; a type that the bundle does not declare is `any`
    let bundleTypeRefs = Dictionary<Address, Id>()
    let declaredBundleTypes = HashSet<Id>()

    let lazyClasses = HashSet()
    let orderedTypes =
        match content with
        | SingleType typ -> [| typ |]
        | Bundle (typs, _, _) ->
            let all = HashSet(typs)
            let ordered = ResizeArray()
            let rec visit typ =
                match current.Classes.TryFind(typ) with
                | None 
                | Some (_, _, None) -> ()
                | Some (_, _, Some c) ->
                    match c.BaseClass with
                    | Some bc ->
                        if all.Contains bc.Entity then
                            visit bc.Entity
                        if lazyClasses.Contains bc.Entity then
                            lazyClasses.Add typ |> ignore
                    | _ -> ()
                    match c.StaticConstructor with
                    | Some _ ->
                        lazyClasses.Add typ |> ignore
                    | _ -> ()
                all.Remove typ |> ignore
                ordered.Add typ
            while all.Count > 0 do
                let typ = Seq.head all
                visit typ
            ordered.ToArray()
    
    let ext = 
        match output with
        | O.JavaScript -> ".js"
        | _ -> ""

    for typ in orderedTypes do
        let className = (typ.Value.FullName.Split([|'.';'+'|]) |> Array.last).Split('`') |> Array.head
        let classId = Id.New className
        let outerClassId = Id.New "_c"
        let classAddrs = ResizeArray()
        let addClassAddr a isMainAddr =
            match a with 
            | { Module = DotNetType m } ->
                if isSingleType then
                    classAddrs.Add(a, m, isMainAddr)
                else
                    for asm in m.Assembly.Split(',') do
                        let m = { m with Assembly = asm }
                        let a = { a with Module = DotNetType m }
                        classAddrs.Add(a, m, isMainAddr)
            | _ -> 
                ()

        let isUnionCase = 
            match current.Classes.TryGetValue(typ) with
            | true, (a, i, cls) ->
                addClassAddr a true
                match cls with
                | None -> ()
                | Some cls ->
                    for KeyValue(me, mi) in cls.Methods do
                        match mi.CompiledForm with
                        | M.GlobalFunc (a, _) ->
                            addClassAddr a false
                        | _ -> 
                            ()
                    for KeyValue(me, mi) in cls.Implementations do
                        match mi.CompiledForm with
                        | M.GlobalFunc (a, _) ->
                            addClassAddr a false
                        | _ -> 
                            ()
                match i with Metadata.CustomTypeInfo.FSharpUnionCaseInfo _ -> true | _ -> false 
            | _ ->
                match current.Interfaces.TryGetValue(typ) with
                | true, { Address = { Module = DotNetType m } as a } ->
                    classAddrs.Add (a, m, true)
                    false
                | _ ->
                    false
        let localClassId =
            if isSingleType || lazyClasses.Contains typ then
                outerClassId
            else
                classId    
        if not isUnionCase then
            for (classAddr, classCodeRes, isMainAddr) in classAddrs do
                if isMainAddr && output <> O.JavaScript && classAddr.Address <> [ "default" ] then
                    // add type export
                    let typeAddr = { classAddr with Address = [ "default" ] }
                    addresses.Add(typeAddr, Var classId)
                
                if isMainAddr && not (addresses.ContainsKey classAddr) then
                    addresses.Add(classAddr, Var localClassId)
                currentScope.Add(classCodeRes.ToResource(ext)) |> ignore
                if isMainAddr && not (classRes.ContainsKey typ) then
                    classRes.Add(typ, (classAddr, classId, localClassId))
            if classAddrs.Count = 0 then
                // not represented as JS class
                classRes.Add(typ, (Address.Global(), classId, localClassId))

    let export isDefault statement =
        match content with
        | SingleType _ -> ExportDecl(isDefault, statement)
        | Bundle (_, SiteletBundle _, _) -> statement
        | Bundle _ -> 
            match statement with
            | ExprStatement(Var _) -> Empty
            | _ -> statement

    let bundleExports = Dictionary<Address, Id>()
    
    let exportWithBundleSupport isDefault typ mOpt addr id statement =
        match content with
        | Bundle (_, SiteletBundle exportedTypes, _) ->
            let bundleExport() =
                bundleExports[addr] <- id
                ExportDecl(false, statement)
            let ignoreVar() =
                match statement with
                | ExprStatement(Var _) -> Empty
                | _ -> statement

            match exportedTypes.TryGetValue(typ) with
            | true, null ->
                bundleExport()
            | true, methods ->
                match mOpt with
                | Some m ->
                    if methods.Contains m then
                        bundleExport()
                    else
                        ignoreVar()
                | _ -> 
                    bundleExport()
            | _ ->
                ignoreVar()
        | _ -> 
            export isDefault statement

    addresses.Add(Address.Lib "import", Var (Id.Import()))
    let safeObject expr = Binary(expr, BinaryOperator.``||``, Object []) 
        
    let getOrImportAddress (sideEffectingImport: bool) (address: Address) =
        match addresses.TryGetValue address with
        | true, v -> v
        | _ ->
            let res =
                match address.Module with
                | StandardLibrary ->
                    match address.Address with
                    | [] -> ()
                    | l -> 
                        let fromJS = List.last l
                        if StandardLibNames.Set.Contains fromJS then
                            jsUsed.Add(fromJS) |> ignore
                    GlobalAccess address    
                | ImportedFile m ->
                    if not (imports.ContainsKey m) then
                        let mi = Dictionary()
                        imports.Add(m, mi)
                    if sideEffectingImport then
                        Undefined
                    else
                        match address.Address with
                        | [] -> ()
                        | l -> 
                            let fromJS = List.last l
                            if StandardLibNames.Set.Contains fromJS then
                                jsUsed.Add(fromJS) |> ignore
                        GlobalAccess address    
                | JavaScriptModule m ->
                    let moduleImports =
                        match imports.TryGetValue m with
                        | true, mi -> mi
                        | _ ->
                            let mi = Dictionary()
                            imports.Add(m, mi)
                            mi
                    if sideEffectingImport then
                        Undefined
                    else
                        let importWhat, importAs =
                            let fromModuleName() = Path.GetFileNameWithoutExtension(m.FileName).Replace('.', '_').Replace('`', '_')
                            match address.Address with
                            | [] -> 
                                "*", fromModuleName()
                            | a -> 
                                let n = List.last a
                                if n = "default" then
                                    n, fromModuleName()
                                else
                                    n, n
                        let i =
                            match moduleImports.TryGetValue importWhat with
                            | true, i -> i
                            | _ ->
                                let i = Id.New(importAs)
                                moduleImports.Add(importWhat, i)
                                i
                        let importedAddress =
                            match address.Address with
                            | [] -> { address with Module = ImportedModule i }
                            | a -> { Module = ImportedModule i; Address = (a |> List.rev |> List.tail |> List.rev) }
                        GlobalAccess importedAddress
                | NpmPackage p ->
                    if sideEffectingImport then
                        let m = { Assembly = ""; FileName = p }
                        match imports.TryGetValue m with
                        | true, _ -> ()
                        | _ ->
                            let mi = Dictionary()
                            imports.Add(m, mi)
                        Undefined
                    else
                        let importWhat, importAs =
                            let fromModuleName() = (p.Split('/') |> Array.last).Replace('.', '_').Replace('`', '_')
                            match address.Address with
                            | [] -> 
                                "*", fromModuleName()
                            | a -> 
                                let n = List.last a
                                if n = "default" then
                                    n, fromModuleName()
                                else
                                    n, n
                        let m = { Assembly = ""; FileName = p }
                        let moduleImports =
                            match imports.TryGetValue m with
                            | true, mi -> mi
                            | _ ->
                                let mi = Dictionary()
                                imports.Add(m, mi)
                                mi
                        let i =
                            match moduleImports.TryGetValue importWhat with
                            | true, i -> i
                            | _ ->
                                let i = Id.New(importAs)
                                moduleImports.Add(importWhat, i)
                                i
                        let importedAddress =
                            match address.Address with
                            | [] -> { address with Module = ImportedModule i }
                            | a -> { Module = ImportedModule i; Address = (a |> List.rev |> List.tail |> List.rev) }
                        GlobalAccess importedAddress
                | DotNetType m ->
                    //let m = 
                    //    match output with
                    //    | O.JavaScript -> { m with Name = m.Name + ".js" }
                    //    | _ -> m
                    let rm = m.ToResource(ext)
                    generatedModules.Add rm |> ignore
                    if currentScope.Contains rm then
                        match address.Address |> List.rev with
                        | [] ->
                            Var (Id.Global())
                        | "default" :: res ->
                            let classVar = addresses[Address.TypeDefaultExport m]
                            res |> List.fold (fun e i -> ItemGet(e, Value (String i), Pure)) classVar
                        | _ ->
                            let name = address.Address.Head
                            let i = Id.New(name, str = isSingleType)
                            if not isSingleType then bundleTypeRefs[address] <- i
                            Var i
                    else
                        let importWhat, importAs =
                            let fromModuleName() = (m.TypeName.Split([| '/'; '.' |]) |> Array.last).Split('`') |> Array.head
                            match address.Address with
                            | [] -> 
                                "*", fromModuleName()
                            | a -> 
                                let n = List.last a
                                if n = "default" then
                                    n, fromModuleName()
                                else
                                    n, n
                        let moduleImports =
                            match imports.TryGetValue rm with
                            | true, mi -> mi
                            | _ ->
                                let mi = Dictionary()
                                imports.Add(rm, mi)
                                mi
                        let i =
                            match moduleImports.TryGetValue importWhat with
                            | true, i -> i
                            | _ ->
                                let i = Id.New(importAs)
                                moduleImports.Add(importWhat, i)
                                i
                        let importedAddress =
                            match address.Address with
                            | [] -> { address with Module = ImportedModule i }
                            | a -> { Module = ImportedModule i; Address = (a |> List.rev |> List.tail |> List.rev) }
                        GlobalAccess importedAddress
                | _ -> GlobalAccess address          
            addresses.Add(address, res)
            
            // TODO: remove, safety check only
            match res with 
            | GlobalAccess { Module = JavaScriptModule _ | DotNetType _ | NpmPackage _ } ->
                failwithf "unexpected import result for %A" address
            | _ -> ()
            
            res
            
    let classIdToOuter = 
        lazy 
        classRes.Values |> Seq.map (fun (_, classId, outerClassId) -> outerClassId, classId) |> dict

    /// the types of a flattened package (a library with dead code elimination), each written to its own module named
    /// by the type's name (the assembly of a proxied type differs from the one of its module)
    let packagedTypes =
        lazy
        Seq.append current.Classes.Keys current.Interfaces.Keys
        |> Seq.map (fun t -> t.Value.FullName.Replace('+', '.'))
        |> HashSet

    /// A type whose module dead code elimination left out of a flattened package: its TypeScript type is any.
    let isLeftOut (a: Address) =
        flattened && output <> O.JavaScript &&
        match a.Module with
        | DotNetType m -> not (packagedTypes.Value.Contains(m.TypeName.Replace('+', '.')))
        | _ -> false

    /// an interface that can be extended or implemented: not one left out of the package (any)
    let isDeclaredType (t: TSType) =
        match t with
        | TSType.Any
        | TSType.Generic (TSType.Any, _) -> false
        | _ -> true

    let tsTypeOfAddress (a: Address) =
        let t = a.Address |> List.rev
        match a.Module with
        | StandardLibrary
        | ImportedFile _ ->
            // an import of the same name (a WebSharper type named Event) is renamed not to hide the global type
            match t with
            | n :: _ when StandardLibNames.Set.Contains n -> jsUsed.Add n |> ignore
            | _ -> ()
            TSType.Named t
        | DotNetType _ when isLeftOut a -> TSType.Any
        // a bundle has no modules to import: a type it does not contain is only used in type positions
        | DotNetType m when not isSingleType && not (currentScope.Contains(m.ToResource(ext))) -> TSType.Any
        | JavaScriptModule _ 
        | NpmPackage _
        | DotNetType _ ->
            let a = 
                if a.Address.IsEmpty then 
                    { a with Address = [ "default" ] } 
                else 
                    a
            match getOrImportAddress false a with
            | GlobalAccess { Module = ImportedModule i; Address = a } ->
                TSType.Imported(i, a |> List.rev)
            | Var i ->
                match classIdToOuter.Value.TryGetValue(i) with
                | true, oi ->
                    TSType.Imported(oi, [])
                | _ ->
                    TSType.Imported(i, [])
            | _ ->
                TSType.Named t
        
        | ImportedModule v -> TSType.Imported(v, t)

    let lookupType (t: TypeDefinition) =
        match allInterfaces.TryFind t with
        | Some i -> TypeTranslator.Interface i
        | _ ->
        match allClasses.TryFind t with
        | Some (a, ct, c) -> TypeTranslator.Class (a, ct, c)
        | _ -> TypeTranslator.Unknown
    
    let typeTranslator = TypeTranslator.TypeTranslator(lookupType, tsTypeOfAddress) 
    
    let inline tsTypeOfDef t = typeTranslator.TSTypeOfDef t
    let inline tsTypeOfConcrete gs i = typeTranslator.TSTypeOfConcrete i
    let inline tsTypeOf gs t = typeTranslator.TSTypeOf t

    let getGenerics j (gs: list<M.GenericParam>) =
        if output = O.JavaScript then [] else
        let gsArr = Array.ofList gs
        gs |> Seq.indexed |> Seq.choose (fun (i, c) ->
            match c.Type with
            | Some t -> None
            | _ ->
                let p = TSType.Param (j + i)
                let cs = c.Constraints |> List.choose (fun t ->
                    match tsTypeOf gsArr t with
                    | TSType.Any -> None
                    | t -> Some t)
                match cs with 
                | [] -> p
                | cs -> TSType.Constraint(p, cs)
                |> Some
        ) |> List.ofSeq

    /// The type of the items, if the interface is IEnumerable<T> or inherits it
    let rec sequenceItemType (i: Concrete<TypeDefinition>) =
        if i.Entity = Definitions.SeqType then List.tryHead i.Generics else
        match allInterfaces.TryFind i.Entity with
        | Some info ->
            let gs = Array.ofList i.Generics
            info.Extends |> List.tryPick (fun e ->
                sequenceItemType { e with Generics = e.Generics |> List.map (fun t -> t.SubstituteGenerics gs) }
            )
        | _ -> None

    /// `[Symbol.iterator]`, so that JavaScript code can iterate a .NET sequence
    let iteratorMethod body gs itemType =
        let info =
            {
                IsStatic = false
                Modifiers = Modifiers.None
                IsAbstract = false
                Kind = MemberKind.Simple
                FuncKind = FuncKind.Normal
            }
        let signature =
            if output = O.JavaScript then TSType.Any else
            TSType.Function(None, [], None, TSType.Generic(TSType.Named [ "Iterator" ], [ tsTypeOf gs itemType ]))
        ClassMethod(info, "[Symbol.iterator]", [], None, body, signature)

    let addGenerics g t =
        match g with
        | [] -> t
        | _ -> 
            match t with
            | TSType.Any
            | TSType.Generic _ -> t
            | _ ->
                TSType.Generic(t, g)

    // global types named in TypeScript annotations (inline templates, Type attributes): an import or a class of the
    // bundle with the same name (a WebSharper type named Event) is renamed not to hide them
    let rec reserveGlobalTypes (t: TSType) =
        let r = reserveGlobalTypes
        match t with
        | TSType.Named (n :: _) -> if StandardLibNames.Set.Contains n then jsUsed.Add n |> ignore
        | TSType.Generic (e, g) -> r e; List.iter r g
        | TSType.Function (t, a, e, res) -> Option.iter r t; a |> List.iter (fst >> r); Option.iter r e; r res
        | TSType.New (a, res) -> List.iter r a; r res
        | TSType.Tuple ts | TSType.Union ts | TSType.Intersection ts -> List.iter r ts
        | TSType.Constraint (t, c) -> r t; List.iter r c
        | TSType.TypeGuard (_, t) | TSType.ObjectOf t -> r t
        | TSType.TypeLiteral m -> m |> List.iter (fun (_, _, t) -> r t)
        | _ -> ()

    let resModule (t: TSType) =
        if output = O.JavaScript then t else 
        reserveGlobalTypes t
        t.ResolveAddress (fun a ->
            if isLeftOut a then TSType.Any else
            match a.Module with
            | DotNetType m when not isSingleType && not (currentScope.Contains(m.ToResource(ext))) ->
                // a bundle has no modules to import: a type it does not contain is only used in type positions
                TSType.Any
            | _ ->
            let a =
                match a.Address with
                | [] -> { a with Address = [ "default" ] }
                | _ -> a
            match getOrImportAddress false a with 
            | Var v ->
                // the class being packaged is referred to by its local id, its type by its name
                match classIdToOuter.Value.TryGetValue(v) with
                | true, c -> TSType.Imported (c, [])
                | _ -> TSType.Imported (v, [])
            | GlobalAccess ({ Module = ImportedModule v; Address = ia }) -> TSType.Imported (v, ia)
            | _ ->
                // an import of the same name (a WebSharper type named Event) is renamed not to hide the global type
                for n in a.Address do
                    if StandardLibNames.Set.Contains n then jsUsed.Add n |> ignore
                TSType.Named a.Address
        )

    /// type arguments for the type of a static member that cannot refer to the type parameters of its class
    let anyParams = Array.create 64 TSType.Any

    let isAccessor kind =
        match kind with
        | MemberKind.Getter | MemberKind.Setter -> true
        | _ -> false

    let bodyTransformer gsArr =
        // the type parameters of a class are not in scope in its `static { }` block (the static constructor)
        // and its static accessors
        let mutable inStaticBlock = false
        let noParams (t: TSType) = if inStaticBlock then t.SubstituteGenerics anyParams else t
        { new Transformer() with
            override this.TransformGlobalAccess a = getOrImportAddress false a

            override this.TransformClassStatic(a) =
                let s = inStaticBlock
                inStaticBlock <- true
                let res = base.TransformClassStatic(a)
                inStaticBlock <- s
                res

            override this.TransformClassMethod(info, n, p, t, b, typ) =
                let s = inStaticBlock
                if info.IsStatic && isAccessor info.Kind then inStaticBlock <- true
                let res = base.TransformClassMethod(info, n, p, t, b, typ)
                inStaticBlock <- s
                res

            override this.TransformSideeffectingImport a = getOrImportAddress true a

            override this.TransformGlobalAccessSet (a, v) = 
                match getOrImportAddress false a with
                | GlobalAccess ga ->
                    GlobalAccessSet(ga, this.TransformExpression v)
                | ItemGet(e, i, _) ->
                    ItemSet(this.TransformExpression e, this.TransformExpression i, this.TransformExpression v)
                | Var i ->
                    VarSet(i, this.TransformExpression v)
                | _ ->
                    failwith "invalid address import"

            override this.TransformItemGet(e, i, p) =
                match e, i with
                | I.GlobalAccess a, I.Value (Literal.String n) when a.Address.IsEmpty ->
                    a.Sub(n) |> getOrImportAddress false
                | _ ->
                    base.TransformItemGet(e, i, p)

            override this.TransformItemSet(e, i, v) =
                match e, i with
                | I.GlobalAccess a, I.Value (Literal.String n) when a.Address.IsEmpty ->
                    match a.Sub(n) |> getOrImportAddress false with
                    | GlobalAccess ga ->
                        GlobalAccessSet(ga, this.TransformExpression v)
                    | ItemGet(e, i, _) ->
                        ItemSet(this.TransformExpression e, this.TransformExpression i, this.TransformExpression v)
                    | _ ->
                        failwith "invalid address import"
                | _ ->
                    base.TransformItemSet(e, i, v)

            override this.TransformId(a) =
                if output = O.JavaScript then 
                    a 
                else 
                    a.ToTSType(tsTypeOf gsArr >> noParams)

            override this.TransformApplication(a, b, c) =
                if output = O.JavaScript then 
                    base.TransformApplication(a, b, c) 
                else 
                    match IgnoreExprSourcePos a, b with
                    | Function ([], _, _, _), _ :: _ when b |> List.forall isPureExpr ->
                        // an F# `fun () -> ...` applied to the arguments of a curried call: TypeScript rejects
                        // the extra arguments, and pure ones have no effect
                        base.TransformApplication(a, [], { c with Params = c.Params |> List.map (resModule >> noParams) })
                    | _ ->
                    base.TransformApplication(a, b, { c with Params = c.Params |> List.map (resModule >> noParams) })

            override this.TransformNew(a, b, c) =
                if output = O.JavaScript then 
                    base.TransformNew(a, b, c) 
                else 
                    base.TransformNew(a, b |> List.map (resModule >> noParams), c)

            override this.TransformCast(a, b) =
                if output = O.JavaScript then 
                    this.TransformExpression b
                else 
                    match a, b with
                    | TSType.Any, IgnoreExprSourcePos (Cast (TSType.Any, _)) ->
                        // `<any><any>x` from nested casts, such as `As` of a cast value
                        this.TransformExpression b
                    | _ ->
                    base.TransformCast(resModule a |> noParams, b)

            override this.TransformNewTuple(a, t) =
                let res = base.TransformNewTuple(a, t)
                // an array literal is inferred as an array, not a tuple, where no type is expected
                let rec isClosed (t: Type) =
                    match t with
                    | ConcreteType c -> c.Generics |> List.forall isClosed
                    | ArrayType (t, _) | ByRefType t -> isClosed t
                    | TupleType (ts, _) -> ts |> List.forall isClosed
                    | FSharpFuncType (a, r) -> isClosed a && isClosed r
                    | VoidType | TSType _ -> true
                    | TypeParameter _ | StaticTypeParameter _ | LocalTypeParameter _ -> false
                // type parameters of a local generic function are erased
                let rec hasLocal (t: Type) =
                    match t with
                    | LocalTypeParameter _ -> true
                    | ConcreteType c -> c.Generics |> List.exists hasLocal
                    | ArrayType (t, _) | ByRefType t -> hasLocal t
                    | TupleType (ts, _) -> ts |> List.exists hasLocal
                    | FSharpFuncType (a, r) -> hasLocal a || hasLocal r
                    | VoidType | TSType _ | TypeParameter _ | StaticTypeParameter _ -> false
                if output <> O.TypeScript || List.isEmpty t || List.length t <> List.length a then res
                elif t |> List.forall isClosed then
                    Cast(resModule (tsTypeOf gsArr (TupleType (t, false))), res)
                elif t |> List.exists hasLocal then
                    let t = t |> List.map (fun t -> if isClosed t then t else TSType TSType.Any)
                    Cast(resModule (tsTypeOf gsArr (TupleType (t, false))), res)
                else res

            override this.TransformFuncDeclaration(a, b, c, d, e) =
                if output = O.JavaScript then
                    base.TransformFuncDeclaration(a, b, c, d, e) 
                else 
                    base.TransformFuncDeclaration(a, b, c, d, e |> List.map resModule)
        }
            
    let addStatement st =
        statements.Add <| ThisTransformer().TransformStatement(st)

    match content with 
    | Bundle (_, SiteletBundle _, _) ->
        let runtime = Id.New("Runtime")
        declarations.Add(ExportDecl(false, Import(None, None, [ "default", runtime], "../WebSharper.Core.JavaScript/Runtime.js")))   
    | _ -> ()

    let implExpr, implSt, implStOpt, implExprOpt =
        if output = O.TypeScriptDeclaration then 
            (fun _ -> Undefined), (fun _ -> Empty), (fun _ -> None), (fun _ -> None)
        else
            (fun getImpl -> getImpl()), (fun getImpl -> getImpl()), (fun getImpl -> Some (getImpl())), (fun getImpl -> Some (getImpl()))
            
    let rec withoutMacros info =
        match info with
        | M.Macro (_, _, Some fb) -> withoutMacros fb
        | _ -> info 

    let mutable baseClass: option<TypeDefinition> = None
    let mutable hasStaticConstructor = false

    // in a bundle, dead code elimination can leave out members of an interface that are not called from the classes
    // implementing it; the interface declaration of the bundle leaves out a member that such a class lacks
    let instanceNames = Dictionary<TypeDefinition, HashSet<string>>()
    let rec instanceNamesOf (td: TypeDefinition) =
        match instanceNames.TryGetValue td with
        | true, names -> names
        | _ ->
            let names = HashSet<string>()
            let add (mi: M.CompiledMember) =
                match withoutMacros mi with
                | M.Instance (_, _, M.Modifier.Abstract) -> () // declared, not implemented
                | M.Instance (n, _, _) -> names.Add n |> ignore
                | _ -> ()
            match current.Classes.TryFind td with
            | Some (_, _, Some c) ->
                for mi in c.Methods.Values do add mi.CompiledForm
                for mi in c.Implementations.Values do add mi.CompiledForm
                c.BaseClass |> Option.iter (fun b -> names.UnionWith(instanceNamesOf b.Entity))
            | _ -> ()
            instanceNames[td] <- names
            names
    let lackedInBundle (intf: TypeDefinition) (name: string) =
        not isSingleType &&
        current.Classes |> Seq.exists (fun (KeyValue(td, (_, _, c))) ->
            match c with
            | Some c when c.HasWSPrototype && c.Implements |> List.exists (fun i -> i.Entity = intf) -> not ((instanceNamesOf td).Contains name)
            | _ -> false
        )
    // the same for the abstract members of a class, which its subclasses in the bundle lack
    let abstractLackedInBundle (cls: TypeDefinition) (name: string) =
        not isSingleType &&
        current.Classes |> Seq.exists (fun (KeyValue(td, (_, _, c))) ->
            match c with
            | Some c when c.HasWSPrototype && td <> cls ->
                let rec extends (b: option<Concrete<TypeDefinition>>) =
                    match b with
                    | Some b when b.Entity = cls -> true
                    | Some b ->
                        match current.Classes.TryFind b.Entity with
                        | Some (_, _, Some bc) -> extends bc.BaseClass
                        | _ -> false
                    | None -> false
                extends c.BaseClass && not ((instanceNamesOf td).Contains name)
            | _ -> false
        )

    let packageClass (typ: TypeDefinition) (a: Address) (ct: M.CustomTypeInfo) (c: M.ClassInfo) =
        match classRes.TryGetValue typ with 
        | false, _ -> ()
        | true, (currentClassAddr, classId, outerClassId) ->

        let isUnion =
            match ct with
            | M.FSharpUnionInfo _ -> true
            | _ -> false
        // a named type of the module: in a bundle, the variable of its references
        let typeNameId (name: string) =
            if isSingleType then Id.New(name, str = true) else
            let ta = { a with Address = [ name ] }
            let i =
                match addresses.TryGetValue ta with
                | true, Var i -> i
                | _ ->
                    let i = Id.New(name)
                    addresses[ta] <- Var i
                    i
            declaredBundleTypes.Add i |> ignore
            i

        let classId_T =
            if isUnion then
                // the union type alias always takes the union's name: for a union with members, the class itself
                // (the default export) gets renamed in the module; the case constructor functions of a union without
                // members are values, so a case named like the union does not clash with the type
                typeNameId (TypeTranslator.UnionTypeName classId.Name.Value)
            else    
                classId

        let gsArr = Array.ofList c.Generics
        let bTr() = bodyTransformer(gsArr)   

        let staticThisTransformer =
            { new Transformer() with
                override this.TransformGlobalAccess a = 
                    if a = currentClassAddr then
                        Var classId
                    else
                        GlobalAccess a
            }

        let typeOfParams (opts: M.Optimizations) gsArr (ps: list<Type>) =
            match opts.FuncArgs with
            | None -> ps |> List.map (tsTypeOf gsArr)
            | Some fa -> 
                (ps, fa) ||> List.map2 (fun p o ->
                    match o with
                    | NotOptimizedFuncArg
                    | RestArg -> tsTypeOf gsArr p
                    | CurriedFuncArg i ->
                        let rec decurry i acc t =
                            if i = 0 then
                                TSType.Lambda(List.rev acc, tsTypeOf gsArr t)
                            else
                                match t with
                                | FSharpFuncType (a, r) ->
                                    decurry (i - 1) (tsTypeOf gsArr a :: acc) r
                                | _ -> failwith "Error decurrying function parameter type"
                        decurry i [] p
                    | TupledFuncArg i -> 
                        match p with
                        | FSharpFuncType (TupleType (ts, _), r) ->
                            TSType.Lambda(ts |> List.map (tsTypeOf gsArr), tsTypeOf gsArr r)
                        | _ -> failwith "Error detupling function parameter type"
                    // F# passes a ByRef (get and set) also where an OutRef or InRef is enough,
                    // the union keeps such object literals from failing the excess property check
                    | OutRefArg ->
                        match p with
                        | ByRefType t ->
                            let t = tsTypeOf gsArr t
                            TSType.Union [
                                TSType.Generic (tsTypeOfAddress TypeTranslator.OutRefAddress, [t])
                                TSType.Generic (tsTypeOfAddress TypeTranslator.ByRefAddress, [t])
                            ]
                        | _ -> failwith "Error handling out ref argument"
                    | InRefArg ->
                        match p with
                        | ByRefType t ->
                            let t = tsTypeOf gsArr t
                            TSType.Union [
                                TSType.Generic (tsTypeOfAddress TypeTranslator.InRefAddress, [t])
                                TSType.Generic (tsTypeOfAddress TypeTranslator.ByRefAddress, [t])
                            ]
                        | _ -> failwith "Error handling in ref argument"                    
                )

        let cgenl = List.length c.Generics
        let thisTSTypeDef = lazy tsTypeOf gsArr (NonGenericType typ)
        let cgen = getGenerics 0 c.Generics
        let thisTSType =
            lazy
            if TypeTranslator.CustomTranslations.ContainsKey typ then
                // for example FSharpRef<T>, a one-element tuple: the type arguments go inside the translation
                tsTypeOf gsArr (GenericType typ (List.init cgenl TypeParameter))
            else
                thisTSTypeDef.Value |> addGenerics cgen

        let thisTSTypeOrUnion =
            lazy 
            if isUnion && c.HasWSPrototype then 
                TSType.OfVar classId |> addGenerics cgen 
            else
                thisTSType.Value

        let members = ResizeArray<Statement>()
         
        let baseClassInfos =
            lazy
            let rec getBaseClassInfo (c: Concrete<TypeDefinition> option, gen: Type[]) =
                match c with
                | Some bc ->
                    match allClasses.[bc.Entity] with
                    | _, _, Some cls ->
                        let gen = bc.Generics |> List.map (fun t -> t.SubstituteGenerics gen) |> Array.ofList
                        Some ((bc.Entity, (cls, gen)), (cls.BaseClass, gen))
                    | _ -> None
                | _ -> None
            (c.BaseClass, Array.init c.Generics.Length TypeParameter) |> List.unfold getBaseClassInfo |> dict

        /// TypeScript accessibility of a member that is not public in .NET. Only in .d.ts: the .ts output and other
        /// assemblies' JavaScript access internal members across classes.
        let accessOf key =
            if output <> O.TypeScriptDeclaration then Modifiers.None
            // printers, JSON encoders and decoders generated by macros
            elif typ.Value.FullName = "$Generated" then Modifiers.Private else
            match c.NonPublic.TryGetValue key with
            | true, a -> a
            | _ -> Modifiers.None

        /// the getter and setter of a property must have the same accessibility in TypeScript: the less restrictive
        let accessorAccess =
            lazy
            let d = Dictionary<bool * string, Modifiers>()
            let add k a =
                d[k] <-
                    match d.TryGetValue k with
                    | true, b ->
                        if a = Modifiers.None || b = Modifiers.None then Modifiers.None
                        elif a = Modifiers.Protected || b = Modifiers.Protected then Modifiers.Protected
                        else Modifiers.Private
                    | _ -> a
            for KeyValue(m, mi) in c.Methods do
                match withoutMacros mi.CompiledForm with
                | M.Instance (n, (MemberKind.Getter | MemberKind.Setter), _) -> add (false, n) (accessOf (M.MethodId m))
                | M.Static (n, _, (MemberKind.Getter | MemberKind.Setter)) -> add (true, n) (accessOf (M.MethodId m))
                | _ -> ()
            d

        /// JavaScript names of the members of the implemented interfaces: a class member with such a name implements
        /// the interface member in JavaScript, so it stays public
        let interfaceMemberNames =
            lazy
            let names = HashSet<string>()
            let visited = HashSet<TypeDefinition>()
            let rec add (i: TypeDefinition) =
                if visited.Add i then
                    match allInterfaces.TryFind i with
                    | Some intf ->
                        for n, _, _ in intf.Methods.Values do names.Add n |> ignore
                        for e in intf.Extends do add e.Entity
                    | _ -> ()
            for i in c.Implements do add i.Entity
            names

        let memberAccess isStatic (m: Method) name kind =
            if not isStatic && interfaceMemberNames.Value.Contains name then Modifiers.None else
            let a =
                match kind with
                | MemberKind.Getter | MemberKind.Setter ->
                    match accessorAccess.Value.TryGetValue((isStatic, name)) with
                    | true, a -> a
                    | _ -> Modifiers.None
                | _ -> accessOf (M.MethodId m)
            // a private instance member can be virtual or override an internal one, which TypeScript only allows
            // between protected members
            if not isStatic && a = Modifiers.Private then Modifiers.Protected else a

        let mem (m: Method) info gc opts intfGen body =
            
            let gsArr = Array.append gsArr (Array.ofList gc)
            let bTr() = bodyTransformer(gsArr)   
            let getSignature baseGen isInstToStatic =         
                if output = O.JavaScript then TSType.Any else
                match IgnoreExprSourcePos body with
                | Function (fargs, _, ret, _) ->
                    //let isUnionCaseMethod =
                    //    if isUnion then
                    //        match m.Value.ReturnType with
                    //        | ConcreteType { Entity = e } ->
                    //            let fn = e.Value.FullName
                    //            fn.StartsWith(typ.Value.FullName + "+")
                    //        | _ -> false
                    //    else false
                    //if isUnionCaseMethod then
                    //    failwithf "unioncasemethod %s method %s" typ.Value.FullName m.Value.MethodName
                    //    let p, r = m.Value.Parameters, m.Value.ReturnType
                    //    let pts = typeOfParams opts gsArr p
                    //    TSType.Lambda(pts, TSType.Intersection [ tsTypeOf gsArr r; thisTSTypeOrUnion.Value ] ) 
                    //else
                        let p, r = 
                            match baseGen with 
                            | None -> 
                                m.Value.Parameters
                                , ret |> Option.defaultValue m.Value.ReturnType
                            | Some ig -> 
                                try
                                    m.Value.Parameters |> List.map (fun p -> p.SubstituteGenerics ig) 
                                    , m.Value.ReturnType.SubstituteGenerics ig 
                                with _ ->
                                    failwithf "failed to substitute interface/override generics: %A to %A" ig m
                        let r =
                            if cgenl = 0 && List.isEmpty gc then
                                match r with
                                | TSType _ -> r
                                | _ -> r.SubstituteGenericsToSame (TSType TSType.Any)
                            else 
                                r
                        let pts = typeOfParams opts gsArr p
                        // parameter types given by a Type attribute (the instance can be the first argument)
                        let pts =
                            let extra = List.length fargs - List.length pts
                            if extra < 0 then pts else
                            List.map2 (fun (a: Id) t ->
                                match a.TSType with
                                | Some ts -> ts
                                | None -> t
                            ) (List.skip extra fargs) pts
                        let argCount = match IgnoreExprSourcePos body with Function (args, _, _, _) -> List.length args | _ -> -1
                        let withThis thisT pts =
                            // the instance is passed as `this`
                            TSType.Function(Some thisT, pts |> List.map (fun t -> t, false), None, tsTypeOf gsArr r)
                        if isInstToStatic then
                            let thisT = tsTypeOf gsArr (NonGenericType typ) |> addGenerics cgen
                            if argCount = List.length pts then withThis thisT pts else TSType.Lambda(thisT :: pts, tsTypeOf gsArr r)
                        else
                            TSType.Lambda(pts, tsTypeOf gsArr r)
                | _ ->
                    let r = m.Value.ReturnType
                    let r =
                        // the value of a nullary union case is shared by all instantiations of a generic union:
                        // never makes it assignable to each of them without falling back to any. In .ts, the
                        // value is created from the class with any type arguments, which is not assignable to never.
                        match r with
                        | ConcreteType ct when output = O.TypeScriptDeclaration && isUnion && m.Value.MethodName.StartsWith "_unique_" && not ct.Generics.IsEmpty ->
                            ConcreteType { ct with Generics = ct.Generics |> List.map (fun _ -> TSType TSType.Never) }
                        | _ -> r
                    match m.Value.Parameters with
                    | [] -> tsTypeOf [||] r
                    | ps ->
                        // a method compiled to a function value
                        TSType.Lambda(typeOfParams opts gsArr ps, tsTypeOf gsArr r)
            let mgen = getGenerics cgenl gc
            
            /// In .d.ts, parameters of generic or unit type are not optional: the `?` would accept a missing argument
            /// for every instantiation. A TypeScript caller passes undefined for unit, as the .ts output does.
            let declarationArgs (s: TSType) (args: Id list) =
                if output <> O.TypeScriptDeclaration then args else
                match s with
                | TSType.Function(_, ta, _, _) ->
                    args |> List.mapi (fun i a ->
                        match List.tryItem i ta with
                        | Some ((TSType.Param _ | TSType.Void), _) -> a.ToNonOptional()
                        | _ -> a
                    )
                | _ -> args

            let func fromInst addr =
                let f = 
                    match getOrImportAddress false addr with
                    | Var f -> 
                        f
                    | a ->
                        failwithf "Func var lookup failed for %A, got %A while writing type %A currentScope=%A" addr a typ (Array.ofSeq currentScope)
                match IgnoreExprSourcePos body with
                | Function (args, thisVar, _, b) ->
                    let f, args =
                        if output = O.JavaScript then f, args else
                        match getSignature intfGen fromInst with
                        | TSType.Function(thisT, a, rest, r) as s ->
                            let aTyp = a |> Array.ofList
                            let args =
                                args |> List.mapi (fun i a ->
                                    match aTyp |> Array.tryItem i with
                                    | Some (t, _) -> a.WithType(Some (TSType t))
                                    | _ -> a
                                )
                                |> declarationArgs s
                            let args =
                                match thisT with
                                | Some thisT when output = O.TypeScriptDeclaration ->
                                    Id.New("this", mut = false, str = true, typ = TSType thisT) :: args
                                | _ -> args
                            f.WithType(Some (TSType r)), args
                        | t ->
                            f.WithType(Some (TSType t)), args
                    // a unit instantiation of a parameter of generic type is called with undefined, so no zero-argument
                    // overload is needed
                    addStatement <| exportWithBundleSupport false typ (Some m) addr f 
                        (FuncDeclaration(f, args, thisVar, implSt(fun () -> bTr().TransformStatement b), cgen @ mgen))
                | e ->
                    let f =
                        if output = O.JavaScript then f else
                        f.WithType(Some (TSType (getSignature intfGen fromInst)))
                    // declared without a value in .d.ts, for example the constants of nullary union cases
                    addStatement <| export false (VarDeclaration(f, implExpr(fun () -> bTr().TransformExpression e)))
            
            match withoutMacros info with
            | M.Instance (mname, mkind, modifier) ->
                match IgnoreExprSourcePos body with
                | Function (args, thisVar, _, b) ->
                    let info = 
                        {
                            IsStatic = false
                            Modifiers = if Option.isSome intfGen then Modifiers.None else memberAccess false m mname mkind
                            IsAbstract = modifier = M.Modifier.Abstract
                            Kind = mkind
                            FuncKind = FuncKind.Normal
                        }
                    let baseGen =
                        match modifier with
                        | M.Modifier.Override bcls ->
                            match baseClassInfos.Value.TryGetValue bcls with
                            | true, (cls, clsGen) ->
                                match m.Value.Generics with
                                | 0 -> clsGen
                                | mgen -> Array.append clsGen (Array.init mgen (fun i -> TypeParameter (cgenl + i)))
                            | _ ->
                                if bcls = typ then
                                    Array.init (cgenl + m.Value.Generics) (fun i -> TypeParameter i)
                                else
                                    [||] // TODO: should this be an error? I don't think it should ever happen
                            |> Some
                        | _ -> intfGen
                    let s = getSignature baseGen false
                    members.Add <| ClassMethod(info, mname, declarationArgs s args, thisVar, implStOpt (fun () -> b), s |> addGenerics mgen)
                // the `<Clone>$` of an abstract record is left out, as the ones overriding it are inlined
                | _ when modifier = M.Modifier.Abstract && output <> O.JavaScript && m.Value.MethodName <> "<Clone>$" && not (abstractLackedInBundle typ mname) ->
                    // an abstract member has no JavaScript, but it is part of the class shape (and makes the class abstract)
                    let info =
                        {
                            IsStatic = false
                            Modifiers = if Option.isSome intfGen then Modifiers.None else memberAccess false m mname mkind
                            IsAbstract = true
                            Kind = mkind
                            FuncKind = FuncKind.Normal
                        }
                    let pts = typeOfParams opts gsArr m.Value.Parameters
                    let args = pts |> List.mapi (fun i _ -> Id.New("_" + string (i + 1), mut = false))
                    let s = TSType.Function(None, pts |> List.map (fun t -> t, false), None, tsTypeOf gsArr m.Value.ReturnType)
                    members.Add <| ClassMethod(info, mname, args, None, None, s |> addGenerics mgen)
                | _ -> ()
            | M.Static (mname, fromInst, mkind) ->
                match IgnoreExprSourcePos body with
                | Function (args, thisVar, ret, b) ->
                    let info = 
                        {
                            IsStatic = true
                            Modifiers = if Option.isSome intfGen then Modifiers.None else memberAccess true m mname mkind
                            IsAbstract = false
                            Kind = mkind
                            FuncKind = FuncKind.Normal
                        }
                    let s = 
                        let s = getSignature intfGen fromInst
                        // an accessor cannot have type parameters
                        if isAccessor mkind then s.SubstituteGenerics anyParams else s |> addGenerics (cgen @ mgen)
                    members.Add <| ClassMethod(info, mname, declarationArgs s args, thisVar, implStOpt (fun () -> staticThisTransformer.TransformStatement b), s)
                | _ ->
                    let info = 
                        {
                            IsStatic = true
                            Modifiers = if Option.isSome intfGen then Modifiers.None else memberAccess true m mname mkind
                            IsOptional = false
                        }
                    let s =
                        let s = getSignature intfGen false
                        match m.Value.Parameters, mgen with
                        | [], [] -> s.SubstituteGenerics anyParams
                        | _ -> s |> addGenerics (cgen @ mgen)
                    members.Add <| ClassProperty(info, mname, s, implExprOpt (fun () -> body))
            | (M.Func _ | M.Remote _ | M.GlobalFunc _) when Option.isNone intfGen && accessOf (M.MethodId m) <> Modifiers.None ->
                () // a function that is not public in .NET is left out of the declarations
            | M.Func (fname, fromInst) ->
                func fromInst (currentClassAddr.Func(fname))
            | M.Remote (fname, _, _) ->
                func false (currentClassAddr.Func(fname))
            | M.GlobalFunc (addr, fromInst) ->
                func fromInst addr
            | _ -> ()

        let propInfo isStatic modifiers isOptional =
            {
                IsStatic = isStatic
                Modifiers = modifiers
                IsOptional = isOptional
            }

        /// `readonly` for a field that cannot be changed in .NET, in .d.ts (the .ts output initializes some fields
        /// outside the constructor)
        let readOnlyIf isReadOnly =
            if isReadOnly && output = O.TypeScriptDeclaration then Modifiers.ReadOnly else Modifiers.None

        if c.HasWSPrototype then
            for KeyValue(fName, f) in c.Fields |> Seq.sortBy (fun f -> f.Value.Order) do
                let access = accessOf (M.FieldId fName) ||| readOnlyIf f.ReadOnly
                let fTyp =
                    if output = O.JavaScript then TSType.Any else
                    let ft =
                        if cgenl = 0 then
                            match f.Type with
                            | TSType _ -> f.Type
                            | _ -> f.Type.SubstituteGenericsToSame (TSType TSType.Any)
                        else
                            f.Type
                    tsTypeOf gsArr ft
                match f.CompiledForm with
                | M.InstanceField name ->
                    // the field of an overriding auto-property, TypeScript only accepts it again with an initial value
                    let isRedeclared =
                        output = O.TypeScript && baseClassInfos.Value.Values |> Seq.exists (fun (b, _) ->
                            b.Fields.Values |> Seq.exists (fun bf -> bf.CompiledForm = M.InstanceField name))
                    members.Add <| ClassProperty(propInfo false access false, name, fTyp, if isRedeclared then Some Undefined else None)
                | M.OptionalField name ->
                    // holds the value itself, and is left out when None
                    let fTyp =
                        match f.Type with
                        | ConcreteType { Generics = [ v ] } as t when output <> O.JavaScript && t.IsOptional -> tsTypeOf gsArr v
                        | _ -> fTyp
                    members.Add <| ClassProperty(propInfo false access true, name, fTyp, None)
                | M.StaticField name ->
                    members.Add <| ClassProperty(propInfo true access false, name, fTyp.SubstituteGenerics anyParams, None)
                | M.IndexedField _ ->
                    () //TODO
                | M.VarField _ -> ()

        for f in c.Fields.Values do
            match f.CompiledForm with
            | M.VarField v ->
                if output <> O.TypeScriptDeclaration then 
                    addStatement <| VarDeclaration(v, Undefined)
            | _ -> ()

        // let mem (m: Method) info gc opts intfGen body =
        for KeyValue(m, mi) in c.Methods do
            mem m mi.CompiledForm mi.Generics mi.Optimizations None mi.Expression
        
        let interfaceInfos =
            lazy
            c.Implements |> Seq.map (fun i ->
                i.Entity, (allInterfaces.[i.Entity], Array.ofList i.Generics)
            ) |> dict

        for KeyValue((i, m), mi) in c.Implementations do
            let intfGen, mParam = 
                match interfaceInfos.Value.TryGetValue i with
                | true, (intf, intfGen) ->
                    let _, _, mg = intf.Methods.[m]
                    match m.Value.Generics with
                    | 0 -> intfGen, mg
                    | mgen -> Array.append intfGen (Array.init mgen (fun i -> TypeParameter (cgenl + i))), mg
                | _ ->
                    //match baseClassInfos.Value.TryGetValue i with
                    //| true, (cls, clsGen) ->
                    //    match m.Value.Generics with
                    //    | 0 -> clsGen
                    //    | mgen -> Array.append clsGen (Array.init mgen (fun i -> TypeParameter (cgenl + i)))
                    //    , 
                    //    cls.Methods.[m].Generics
                    //| _ ->
                    //    if i = typ then
                    //        Array.init (cgenl + m.Value.Generics) (fun i -> TypeParameter i), []
                    //    else
                            [||], [] // TODO: should this be an error? I don't think it should ever happen
            mem m mi.CompiledForm mParam M.Optimizations.None (Some intfGen) mi.Expression

        // members of different interfaces can have the same name, like the Count of IReadOnlyCollection<T> and ICollection<T>:
        // JavaScript uses the last one, TypeScript does not allow it
        let lastMembers = HashSet()
        for i = members.Count - 1 downto 0 do
            match members[i] with
            | ClassMethod ({ IsStatic = false; IsAbstract = false } as info, n, _, _, Some _, _) ->
                if not (lastMembers.Add (n, info.Kind)) then members.RemoveAt i
            | _ -> ()

        let hasGetEnumerator =
            members |> Seq.exists (function
                | ClassMethod ({ IsStatic = false; IsAbstract = false; Kind = MemberKind.Simple }, "GetEnumerator", [], _, _, _) -> true
                | _ -> false
            )
        if hasGetEnumerator then
            c.Implements |> List.tryPick sequenceItemType |> Option.iter (fun itemType ->
                let body() = Return (JSRuntime.IteratorOf (Appl(ItemGet(JSThis, Value (String "GetEnumerator"), Pure), [], NonPure, Some 0)))
                members.Add (iteratorMethod (implStOpt body) gsArr itemType)
            )

        let constructors = ResizeArray<string * Id option * Id list * Statement * TSType>()
        /// a constructor that is not public is protected: TypeScript code cannot call it, but can subclass the class,
        /// as .NET code of a friend assembly can
        let ctorAccess ctor =
            if accessOf (M.ConstructorId ctor) = Modifiers.None then Modifiers.None else Modifiers.Protected
        let ctorSigs = ResizeArray<Statement>()

        let isAbstractClass =
            lazy
            c.Methods.Values |> Seq.exists (fun mi ->
                match withoutMacros mi.CompiledForm with
                | M.Instance (_, _, M.Modifier.Abstract) -> true
                | _ -> false
            )

        /// A static factory for a constructor taking a tag, `static New_1(x) { return new C("New_1", x); }`. Not for
        /// abstract classes and constructors that are not public. A subclass inherits the static members of its base
        /// class, and TypeScript requires its own ones with the same name to be compatible: a factory is left out (the
        /// subclass inherits that of the base class) if it takes more arguments than a base class factory of the same
        /// name or arguments of other types, or if the base class is generic and the subclass sets its type arguments.
        let addFactory (ctor: Constructor) name (args: Id list) getSignature =
            let rec inherits (sub: Type) (sup: Type) =
                match sub, sup with
                | ConcreteType s, ConcreteType b ->
                    s.Entity = b.Entity ||
                    match allClasses.TryFind s.Entity with
                    | Some (_, _, Some { BaseClass = Some sb }) when sb.Entity <> Definitions.Object -> inherits (ConcreteType sb) sup
                    | _ -> false
                | _ -> false
            let compatible (p: Type) (bp: Type) =
                p = bp
                || inherits p bp
                || inherits bp p
                ||
                let tp = tsTypeOf gsArr p
                tp = TSType.Any ||
                let tbp = tsTypeOf gsArr bp
                tbp = TSType.Any || tp = tbp
            let conflictsWithBase() =
                let ownGenerics = Array.init c.Generics.Length TypeParameter
                baseClassInfos.Value.Values |> Seq.exists (fun (bcls: M.ClassInfo, bgen: Type[]) ->
                    bcls.Constructors |> Seq.exists (fun (KeyValue (bctor, bct)) ->
                        match withoutMacros bct.CompiledForm with
                        | M.New (Some n) when n = name && not (bcls.NonPublic.ContainsKey (M.ConstructorId bctor)) ->
                            let pars = ctor.Value.CtorParameters
                            let bpars = bctor.Value.CtorParameters
                            bgen.Length > 0 && bgen <> ownGenerics
                            || pars.Length > bpars.Length
                            || (pars, List.take pars.Length bpars)
                               ||> List.exists2 (fun p bp -> not (compatible p (bp.SubstituteGenerics bgen)))
                        | _ -> false
                    )
                )
            if factories && not (c.NonPublic.ContainsKey (M.ConstructorId ctor)) && not isAbstractClass.Value && not (conflictsWithBase()) then
                let fargs = args |> List.map (fun (a: Id) -> Id.New(?name = a.Name, mut = false, opt = a.IsOptional))
                let typeArgs = cgen |> List.map (function TSType.Constraint (t, _) -> t | t -> t)
                let body() = Return (New (Var classId, typeArgs, Value (String name) :: List.map Var fargs))
                let info =
                    {
                        IsStatic = true
                        Modifiers = Modifiers.None
                        IsAbstract = false
                        Kind = MemberKind.Simple
                        FuncKind = FuncKind.Normal
                    }
                let s = getSignature false (Some name)
                members.Add (ClassMethod(info, name, fargs, None, implStOpt body, s |> addGenerics cgen))
                true
            else false

        /// public tagged constructors without a factory
        let mutable taggedWithoutFactory = false

        /// overload signatures must have the same accessibility; with factories for all public ones, they are not the
        /// API of the class and are protected (subclasses call them)
        let taggedCtorAccess() =
            if c.Constructors.Keys |> Seq.forall (fun ctor -> ctorAccess ctor <> Modifiers.None) then Modifiers.Protected
            elif factories && output = O.TypeScriptDeclaration && not taggedWithoutFactory then Modifiers.Protected
            else Modifiers.None

        for KeyValue(ctor, ct) in c.Constructors do
            let getSignature isNew nameOpt =         
                if output = O.JavaScript then TSType.Any else
                let pts = typeOfParams ct.Optimizations gsArr ctor.Value.CtorParameters
                if isNew then
                    let cpts =
                        match nameOpt with
                        | Some name -> TSType.Named [ "\"" + name + "\"" ] :: pts
                        | _ -> pts
                    TSType.New(cpts, thisTSType.Value)
                else
                    TSType.Function(None, pts |> List.map (fun a -> a, false), None, thisTSType.Value)

            match withoutMacros ct.CompiledForm with
            | M.New None ->
                if ct.Expression <> Undefined then
                    match ct.Expression with
                    | Function ([], _, _, I.Empty) 
                    | Function ([], _, _, I.ExprStatement(I.Application(I.Base, [], _))) -> 
                        if ctorAccess ctor <> Modifiers.None then
                            members.Add (ClassConstructor ([], None, None, getSignature true None, ctorAccess ctor))
                    | Function (args, thisVar, _, b) ->                  
                        let args = List.map (fun x -> x, Modifiers.None) args
                        members.Add (ClassConstructor (args, thisVar, implStOpt (fun () -> b), getSignature true None, ctorAccess ctor))
                    | _ ->
                        failwithf "Invalid form for translated constructor"

            | M.New (Some name) ->
                match ct.Expression with
                | Function (args, thisVar, _, b) ->                  
                    constructors.Add(name, thisVar, args, b, getSignature true (Some name))
                    if not (addFactory ctor name args getSignature) && ctorAccess ctor = Modifiers.None then
                        taggedWithoutFactory <- true
                    //let info =
                    //    {
                    //        IsStatic = true
                    //        IsPrivate = false
                    //        Kind = MemberKind.Simple
                    //    }
                    //let ctorBody() =
                    //    Return (New (JSThis, [], Value (String name) :: (args |> List.map Var)))
                    //members.Add (ClassMethod(info, name, args, thisVar, implStOpt ctorBody, getSignature false None |> addGenerics cgen))
                | _ ->
                    failwithf "Invalid form for translated constructor"
            | M.Func (name, _) ->
                match ct.Expression with 
                | Function (args, thisVar, _, b) ->  
                    let f = 
                        match getOrImportAddress false (currentClassAddr.Func(name)) with
                        | Var f -> f
                        | a ->
                            failwithf "Func var lookup failed for %A, got %A while writing type %A currentScope=%A" (currentClassAddr.Func(name)) a typ (Array.ofSeq currentScope)
                            //Id.New(name, mut = false, str = true)
                    let f, args =
                        // for example the `New` function of a record without members
                        match getSignature false None with
                        | TSType.Function(_, ta, _, r) ->
                            f.WithType(Some (TSType r)),
                            args |> List.mapi (fun i a ->
                                match List.tryItem i ta with
                                | Some (t, _) -> a.WithType(Some (TSType t))
                                | _ -> a
                            )
                        | _ -> f, args
                    addStatement <| export false (FuncDeclaration(f, args, thisVar, implSt (fun () -> bTr().TransformStatement b), cgen))
                | _ ->
                    failwithf "Invalid form for translated constructor"
            | M.Static (name, _, kind) ->
                match ct.Expression with 
                | Function (args, thisVar, _, b) ->  
                    let info =
                        {
                            IsStatic = true
                            Modifiers = accessOf (M.ConstructorId ctor)
                            IsAbstract = false
                            Kind = kind
                            FuncKind = FuncKind.Normal
                        }
                    members.Add (ClassMethod(info, name, args, thisVar, implStOpt (fun () -> b), getSignature false None |> addGenerics cgen))
                | _ ->
                    failwithf "Invalid form for translated constructor"
            | _ -> ()                            

        let baseType, bgen, bc, isObjBase =
            let tryFindClass c =
                match refMeta.Classes.TryFind c with
                | Some _ as res -> 
                    if refMeta.Interfaces.ContainsKey c then None else res
                | _ -> 
                    if current.Interfaces.ContainsKey c then None else current.Classes.TryFind c
            match c.BaseClass |> Option.bind (fun b -> tryFindClass b.Entity) with
            | Some ({ Module = StandardLibrary }, _, Some { Type = Some TSType.Any }) when output = O.TypeScriptDeclaration ->
                // a declaration cannot extend a global class that has no type, allow using any inherited member instead
                members.Add <| ClassProperty(propInfo false Modifiers.None false, ClassMemberName.IndexSignature, TSType.Any, None)
                None, [], None, false
            | Some (ba, _, _) -> 
                let bgen =
                    if output = O.JavaScript then [] else
                    c.BaseClass.Value.Generics |> List.map (tsTypeOf [||])
                Some (getOrImportAddress false ba), bgen, Some c.BaseClass.Value.Entity, c.BaseClass.Value.Entity = Definitions.Object
            | _ -> None, [], None, false

        baseClass <- bc

        if constructors.Count > 0 then
            let index = Id.New("i", mut = false)
            let maxArgs = constructors |> Seq.map (fun (_, _, a, _, _) -> List.length a) |> Seq.max
            let cArgs = List.init maxArgs (fun _ -> Id.New(mut = false, opt = true))
            let cThis = Id.NewThis()
            
            let ctorData = Dictionary()
            for (name, thisVar, args, body, tsSig) in constructors do
                let body = 
                    match thisVar with
                    | Some t -> ReplaceId(t, cThis).TransformStatement(body)
                    | _ -> body
                
                let tryPickSplit chooser list =
                    let rec p acc rest =
                        match rest with
                        | h :: t ->
                            match chooser h with
                            | None -> p (h :: acc) t
                            | res -> Some (List.rev acc), res, if List.isEmpty t then None else Some t
                        | [] ->
                           None, None, Some list 
                    p [] list

                let beforeCtor, chainedCtor, bodyRest =
                    match body with
                    | I.Block (I.ExprStatement (I.Application(I.JSThis, I.Value(String baseName) :: baseArgs, _)) :: r) ->
                        None, Some (baseName, baseArgs), Some (Block r)                                        
                    | I.ExprStatement (I.Application(I.JSThis, I.Value(String baseName) :: baseArgs, _)) ->
                        None, Some (baseName, baseArgs), None
                    | I.ExprStatement (I.Sequential(I.Application(I.JSThis, I.Value(String baseName) :: baseArgs, _) :: r)) ->
                        None, Some (baseName, baseArgs), Some (ExprStatement (Sequential r))
                    | I.ExprStatement (I.Application(I.Base, [], _)) ->
                        if Option.isSome baseType then
                            None, None, Some body
                        else
                            None, None, None
                    | I.Block list ->
                        let b, c, r = 
                            list |> tryPickSplit (
                                function
                                | I.ExprStatement (I.Application(I.JSThis, I.Value(String baseName) :: baseArgs, _)) -> Some (baseName, baseArgs)
                                | _ -> None
                            )
                        b |> Option.map CombineStatements, c, r |> Option.map CombineStatements
                    | I.ExprStatement (I.Sequential list) ->
                        let b, c, r = 
                            list |> tryPickSplit (
                                function
                                | I.Application(I.JSThis, I.Value(String baseName) :: baseArgs, _) -> Some (baseName, baseArgs)
                                | _ -> None
                            )
                        b |> Option.map (CombineExpressions >> ExprStatement), c, r |> Option.map (CombineExpressions >> ExprStatement)
                    | _ -> 
                        None, None, Some body
                ctorData.Add(name, (args, beforeCtor, chainedCtor, bodyRest, tsSig))

            // calculate order of constructors so chained constructors work,
            // adding those with no dependencies first, so we will need to reverse in the end
            let addedCtors = HashSet()
            let orderedCtorData = ResizeArray<Statement option * string * Id list * (string * Expression list) option * Statement option * TSType>()
            let mutable isLoopConstr = true
            while ctorData.Count > 0 do
                isLoopConstr <- true
                for KeyValue(name, (args, beforeCtor, chainedCtor, bodyRest, tsSig)) in ctorData |> Array.ofSeq do
                    let okToAdd =
                        match chainedCtor with
                        | None -> true
                        | Some (ccName, _) -> addedCtors.Contains ccName
                    if okToAdd then
                        addedCtors.Add name |> ignore
                        //let chainedCtorArgsNum = match chainedCtor with Some (_, a) -> a.Length | None -> 0
                        orderedCtorData.Add (beforeCtor, name, args, 
                            chainedCtor |> Option.map (fun (n, a) -> n, a), 
                            bodyRest, tsSig
                        )
                        ctorData.Remove name |> ignore
                        isLoopConstr <- false
                if isLoopConstr then failwith <| sprintf "Looping constructors found in %s" typ.Value.FullName
 
            orderedCtorData.Reverse()
            
            // signatures
            if output <> O.JavaScript then
                for (_, _, args, _, _, tsSig) in orderedCtorData do
                    let allArgs = List.map (fun x -> x, Modifiers.None) (index :: args)
                    members.Add (ClassConstructor (allArgs, Some cThis, None, tsSig, taggedCtorAccess()))

            // implementation
            if output <> O.TypeScriptDeclaration then
                // with a single constructor that chains to no other one, every constructor ends up there:
                // no need to check the index, and the base constructor call is not inside a branch (TypeScript
                // requires `super()` before `this` on every path)
                let singleTerminal =
                    orderedCtorData |> Seq.filter (fun (_, _, _, chainedCtor, _, _) -> Option.isNone chainedCtor) |> Seq.length = 1
                // the parameters are then those of this constructor
                let cArgs, terminalArgs =
                    match orderedCtorData |> Seq.tryPick (fun (_, name, args, chainedCtor, _, _) -> if Option.isNone chainedCtor then Some (name, args) else None) with
                    | Some (name, args) when singleTerminal && args |> List.forall (fun a -> not a.IsRest) ->
                        let named = args |> List.map (fun a -> Id.New(?name = a.Name, opt = true))
                        named @ List.skip named.Length cArgs, Some name
                    | _ -> cArgs, None
                let replaceIds (ids: list<Id * Id>) (st: Statement) = ReplaceIds(dict ids).TransformStatement st
                let isUsedInFunction (v: Id) (st: Statement) =
                    let mutable found = false
                    let check b = if CountVarOccurence(v).GetForStatement b > 0 then found <- true
                    { new Visitor() with
                        override this.VisitFunction(_, _, _, b) = check b
                        override this.VisitFuncDeclaration(_, _, _, b, _) = check b
                    }.VisitStatement st
                    found
                let cBody =
                    let origIndices = Dictionary()
                    [ 
                        for (beforeCtor, name, args, chainedCtor, bodyRest, _) in orderedCtorData do
                            match chainedCtor with
                            | Some (ccName, ccArgs) ->
                                let mutable oiOpt = None
                                match bodyRest with 
                                | Some _ ->
                                    let oi = Id.New(mut=false)
                                    yield VarDeclaration(oi, Undefined)
                                    origIndices.Add(name, oi)
                                    oiOpt <- Some oi
                                | _ -> ()
                                let isUsedAfter a =
                                    match bodyRest with
                                    | Some b -> CountVarOccurence(a).GetForStatement b > 0
                                    | _ -> false
                                // an argument has its own variable only if it is needed after its parameter gets the
                                // value for the chained constructor
                                let setsArgs = ccArgs |> List.map ExprStatement
                                let direct, copied =
                                    Seq.zip args cArgs |> Seq.indexed |> List.ofSeq |> List.partition (fun (i, (a, _)) ->
                                        not a.IsRest && not (isUsedAfter a)
                                        && setsArgs |> Seq.skip (min (i + 1) setsArgs.Length) |> Seq.forall (fun s -> CountVarOccurence(a).GetForStatement s = 0)
                                        && Seq.append (Option.toList beforeCtor) setsArgs |> Seq.forall (fun s -> not (isUsedInFunction a s))
                                    )
                                let direct = direct |> List.map snd
                                let copied = copied |> List.map (fun (_, (a, ca)) -> a, ca, isUsedAfter a)
                                for a, _, usedAfter in copied do
                                    if usedAfter then yield VarDeclaration (a, Undefined)
                                let setters =
                                    [
                                        // set original arg vars
                                        match oiOpt with
                                        | Some oi -> 
                                            yield VarSetStatement (oi, Value (Bool true))
                                        | _ -> ()
                                        for a, ca, usedAfter in copied do
                                            if usedAfter then yield VarSetStatement (a, Var ca)
                                            else yield VarDeclaration (a, Var ca)
                                        // code before calling chained constructor
                                        match beforeCtor with
                                        | Some bcOpt ->
                                            yield replaceIds direct bcOpt
                                        | _ -> ()
                                        // redirect to chained constructor
                                        if terminalArgs <> Some ccName then
                                            yield VarSetStatement(index, Value (String ccName))
                                        for v, vv in Seq.zip cArgs ccArgs do
                                            match VarSetStatement(v, vv) |> replaceIds direct with
                                            | I.ExprStatement (I.VarSet (_, I.Var a)) when a = v -> ()
                                            | s -> yield s
                                    ]
                                yield If((Var index) ^== Value (String name), Block setters, Empty)
                            | _ -> ()
                        let terminals =
                            [
                                for (_, name, args, chainedCtor, bodyRest, _) in orderedCtorData do
                                    match chainedCtor, bodyRest with
                                    | None, Some br when terminalArgs = Some name ->
                                        yield name, [ br |> replaceIds (List.zip args (List.take (List.length args) cArgs)) ]
                                    | None, Some br ->
                                        yield name, [
                                            // set original arg vars
                                            for (a, ca) in Seq.zip args cArgs do
                                                yield VarDeclaration (a, Var ca)
                                            yield br
                                        ]
                                    | _ -> ()
                            ]
                        // code after a chained constructor call uses `this` too: the last constructor is then an `else`
                        // branch, so that the base constructor is called on every path
                        let allCallBase =
                            origIndices.Count > 0 && Option.isSome baseType
                            && (orderedCtorData |> Seq.forall (fun (_, _, _, chainedCtor, bodyRest, _) ->
                                Option.isSome chainedCtor || Option.isSome bodyRest))
                        if singleTerminal then
                            for _, body in terminals do yield! body
                        elif allCallBase then
                            let last = List.last terminals |> snd |> Block
                            yield
                                (terminals |> List.take (terminals.Length - 1), last)
                                ||> List.foldBack (fun (name, body) rest -> If((Var index) ^== Value (String name), Block body, rest))
                        else
                            for name, body in terminals do
                                yield If((Var index) ^== Value (String name), Block body, Empty)
                        for (_, name, args, _, bodyRest, _) in orderedCtorData do
                            match origIndices.TryGetValue name, bodyRest with
                            | (true, oi), Some br ->
                                yield If(Var oi, br, Empty)
                            | _ -> ()
                    ]

                let allArgs = List.map (fun x -> x, Modifiers.None) (index :: cArgs)
                members.Add (ClassConstructor (allArgs, Some cThis, implStOpt (fun () -> Block cBody), TSType.Any, Modifiers.None))
        
        let mutable isFSharpType = false

        match ct with
        | M.FSharpUnionInfo u when Option.isNone c.Type ->         
            //let tags() = u.Cases |> List.mapi (fun i c -> c.Name, MemberKind.Simple, Value (Int i)) |> Object
            //addStatement <| export false (VarDeclaration(Id.New("Tags", mut = false, str = true), implExpr tags))
            isFSharpType <- true

            if members.Count > 0 then
                let maxFieldLength = 
                    u.Cases |> Seq.map (fun c ->
                        match c.Kind with
                        | M.NormalFSharpUnionCase fs -> List.length fs
                        | _ -> 0
                    ) |> Seq.max

                // the class is always intersected with the case interfaces (the union alias), so these must not be any,
                // which would swallow the case types: a number tag and unknown fields narrow to the case field types.
                // The .ts output still reads some fields without a cast to the case (for example in loops), so it keeps any.
                let tagType, fieldType =
                    match output with
                    | O.JavaScript -> TSType.Any, TSType.Any
                    | O.TypeScript -> TSType.Number, TSType.Any
                    | _ -> TSType.Number, TSType.Basic "unknown"
                members.Add <| ClassProperty(propInfo false (readOnlyIf true) false, "$", tagType, None)
                for i in 0 .. maxFieldLength - 1 do
                    members.Add <| ClassProperty(propInfo false (readOnlyIf true) false, "$" + string i, fieldType, None)
            
            if output <> O.JavaScript then
                
                let ucTypes = ResizeArray()
                for uci, uc in u.Cases |> Seq.indexed do

                    let tagMem() =
                        ClassProperty(propInfo false (readOnlyIf true) false, "$", TSType.Basic (string uci), None)
                    let ucName = TypeTranslator.UnionCaseTypeName classId.Name.Value uc.Name
                    // the alias refers to the case interface by its id: a bundle can rename it
                    let ucId = lazy typeNameId ucName
                    let ucType() = TSType.Imported(ucId.Value, []) |> addGenerics cgen
                    match uc.Kind with
                    | M.NormalFSharpUnionCase fs ->
                        let ucmems =
                            fs |> List.mapi (fun i f ->
                                let fTyp =
                                    if output = O.JavaScript then TSType.Any else
                                    tsTypeOf gsArr f.UnionFieldType
                                ClassProperty(propInfo false (readOnlyIf true) false, "$" + string i, fTyp, None)
                            )
                        addStatement <| export false ( 
                            Interface(ucId.Value, [], tagMem() :: ucmems, cgen)
                        )
                        ucTypes.Add(ucType())
                    | M.ConstantFSharpUnionCase v -> 
                        ucTypes.Add(TSType.Basic v.TSType)
                    | M.SingletonFSharpUnionCase ->
                        addStatement <| export false (
                            Interface(ucId.Value, [], [ tagMem() ], cgen)
                        )
                        ucTypes.Add(ucType())

                if not (TypeTranslator.CustomTranslations.ContainsKey typ) then
                    let t =
                        if c.HasWSPrototype then
                            TSType.Intersection [ thisTSTypeOrUnion.Value; TSType.Union (List.ofSeq ucTypes) ]
                        else
                            TSType.Union (List.ofSeq ucTypes)
                    addStatement <| export false (
                        Alias(classId_T, cgen, t)
                    )

        | M.FSharpRecordInfo r when Option.isNone c.Type ->     
            isFSharpType <- true

            if not c.HasWSPrototype && output <> O.JavaScript then
                let rmems =
                    r |> List.map (fun f ->
                        let fTyp =
                            if output = O.JavaScript then TSType.Any else
                            match f.RecordFieldType with
                            | ConcreteType { Generics = [ v ] } as t when f.Optional && t.IsOptional ->
                                // an [<OptionalField>] holds the value itself, and is left out when None
                                tsTypeOf gsArr v
                            | t -> tsTypeOf gsArr t
                        ClassProperty(propInfo false (readOnlyIf (not f.IsMutable)) f.Optional, f.JSName, fTyp, None)
                    )
                addStatement <| export true (
                    Interface(classId, [], rmems, cgen)
                )

        | _ when not c.HasWSPrototype && output <> O.JavaScript && Option.isNone c.Type
                && not (typ.Value.FullName.Contains "<") // compiler-generated, e.g. anonymous records
                && not (TypeTranslator.CustomTranslations.ContainsKey typ) ->
            // a class without prototype is a plain object: declare the shape of its instance fields
            let fmems =
                c.Fields |> Seq.choose (fun (KeyValue (_, f)) ->
                    match f.CompiledForm with
                    | M.InstanceField n | M.OptionalField n ->
                        Some (f.Order, ClassProperty(propInfo false (readOnlyIf f.ReadOnly) (match f.CompiledForm with M.OptionalField _ -> true | _ -> false), n, tsTypeOf gsArr f.Type, None))
                    | _ -> None
                )
                |> Seq.sortBy fst |> Seq.map snd |> List.ofSeq
            // interfaces have no fields, and are declared by packageInterface
            if not (List.isEmpty fmems) && not (current.Interfaces.ContainsKey typ) then
                addStatement <| export true (
                    Interface(classId, [], fmems, cgen)
                )

        | _ -> ()
        //| _ ->
        //    if c.HasWSPrototype then
        //        packageCtor addr <| ClassExpr(None, baseType, List.ofSeq members) 

        hasStaticConstructor <- 
            if output <> O.TypeScriptDeclaration then
                match c.StaticConstructor with
                | Some st -> 
                    members.Add <| ClassStatic(staticThisTransformer.TransformStatement st)
                    true
                | _ ->
                    false
            else
                false

        let packageLazyClass classDecl classExpr =
            // In TypeScript output, the class is declared inside the factory function instead of returned as an expression:
            // - there are no abstract class expressions
            // - a class expression is checked to infer the type of the Lazy call, a circular reference if the base class
            //   has members using this class
            let declareInside lazyClass =
                if output <> O.TypeScript then lazyClass else
                { new Transformer() with
                    override this.TransformFunction(args, thisVar, ret, body) =
                        let rec statements e =
                            match IgnoreExprSourcePos e with
                            | Sequential es -> es |> List.collect statements
                            | ClassExpr(Some cid, b, m, g, bg) -> [ Class(cid, b, [], m, g, bg); Return (Var cid) ]
                            | e -> [ ExprStatement e ]
                        match IgnoreStatementSourcePos body with
                        | Return e -> Function(args, thisVar, ret, Block (statements e))
                        | _ -> Function(args, thisVar, ret, body)
                }.TransformExpression lazyClass
            let withLazy() =
                Block [
                    VarDeclaration(outerClassId, bTr().TransformExpression (declareInside (JSRuntime.Lazy classExpr)))
                    if output = O.TypeScript then
                        // the value is the class, the type is its instance type, as for a class declaration
                        Alias(outerClassId, cgen, TSType.Generic(TSType.Named [ "InstanceType" ], [ TSType.Typeof outerClassId |> addGenerics cgen ]))
                        // the class name is only in scope inside the Lazy call, functions outside use it as a type too
                        Alias(classId, cgen, TSType.Generic(TSType.Named [ "InstanceType" ], [ TSType.Typeof outerClassId |> addGenerics cgen ]))
                    exportWithBundleSupport true typ None currentClassAddr outerClassId (ExprStatement(Var outerClassId))              
                ]
            if isSingleType then
                let withoutLazy =
                    classDecl
                    |> bTr().TransformStatement 
                    |> SubstituteVar(outerClassId, Var classId).TransformStatement
                    |> exportWithBundleSupport true typ None currentClassAddr outerClassId
                addStatement <| LazyClass(withoutLazy, withLazy())    
            else
                addStatement <| withLazy()                

        let packageClass classDecl = 
            let trClassDecl =
                classDecl
                |> bTr().TransformStatement 
                |> SubstituteVar(outerClassId, Var classId).TransformStatement
            addStatement <| exportWithBundleSupport true typ None currentClassAddr outerClassId trClassDecl      

        if c.HasWSPrototype || members.Count > 0 then
            let classExpr setInstance = 
                ClassExpr(Some classId, baseType, 
                    ClassStatic (VarSetStatement(outerClassId, Cast(TSType.Any, setInstance(JSThis)))) 
                    :: List.ofSeq members, cgen, bgen)
            let implements =
                if output = O.JavaScript then [] else
                // with dead code elimination (a flattened package, or a bundle), the class can lack members of an interface
                // it implements; TypeScript types are structural, so the class is still usable as the interface where it has the members
                let implementsAll =
                    if not flattened && isSingleType then fun _ -> true else
                    let names = HashSet<string>()
                    let addNames (cls: M.ClassInfo) =
                        for mi in cls.Methods.Values do
                            match withoutMacros mi.CompiledForm with
                            | M.Instance (n, _, _) -> names.Add n |> ignore
                            | _ -> ()
                    addNames c
                    for bcls, _ in baseClassInfos.Value.Values do addNames bcls
                    let rec all (i: TypeDefinition) =
                        match allInterfaces.TryFind i with
                        | Some intf ->
                            intf.Methods.Values |> Seq.forall (fun (n, _, _) -> names.Contains n)
                            && intf.Extends |> List.forall (fun e -> all e.Entity)
                        | _ -> true
                    fun (i: Concrete<TypeDefinition>) -> all i.Entity
                c.Implements |> List.filter implementsAll |> List.map typeTranslator.TSInterfaceTypeOfConcrete
                |> List.filter isDeclaredType
            let classDecl = Class(classId, baseType, implements, List.ofSeq members, cgen, bgen)
            match baseType with
            | Some b ->
                let needsLazy = 
                    output <> O.TypeScriptDeclaration
                    && (
                        if isSingleType then 
                            Option.isNone c.Type
                        else
                            lazyClasses.Contains typ
                    ) 
                if needsLazy then
                    packageLazyClass classDecl <| fun i ->
                        if isObjBase then
                            classExpr i
                        else
                            Sequential [
                                JSRuntime.Force(b)
                                classExpr i
                            ]
                else
                    packageClass classDecl
            | None ->
                let needsLazy = 
                    output <> O.TypeScriptDeclaration 
                    && (
                        if isSingleType then
                            c.HasWSPrototype && Option.isNone c.Type && typ <> Definitions.Object && not isFSharpType
                        else
                            lazyClasses.Contains typ
                    ) 
                if needsLazy then
                    packageLazyClass classDecl classExpr
                else
                    packageClass classDecl
    
    let packageInterface (typ: TypeDefinition) (i: M.InterfaceInfo) =
        match classRes.TryGetValue typ with 
        | false, _ -> ()
        | true, (currentClassAddr, classId, outerClassId) ->

        let className = classId.Name.Value
        let igen = List.length i.Generics
        let gen = getGenerics 0 i.Generics
        let gsArr = Array.ofList i.Generics
        let inlineMethods =
            match untrimmed.Classes.TryFind(typ) with
            | Some (_, _, Some c) -> 
                c.Methods.Keys |> Array.ofSeq
            | _ ->
                [||]
        if output <> O.JavaScript then
            let imems =
                i.Methods |> Seq.choose (fun (KeyValue (m, (n, k, gc))) ->
                    // if method has a default implementation, it might not be declared on types using it in JS
                    if inlineMethods |> Array.contains m then None else
                    if lackedInBundle typ n then None else

                    let gsArr = Array.append gsArr (Array.ofList gc)
                    let args, argTypes =
                        m.Value.Parameters |> List.mapi (fun i p ->
                            let fTyp =
                                if output = O.JavaScript then TSType.Any else
                                tsTypeOf gsArr p
                            Id.New(string ('a' + char i), mut = false, str = true), fTyp
                        ) |> List.unzip
                    let signature = 
                        if output = O.JavaScript then TSType.Any else
                        TSType.Lambda(argTypes, tsTypeOf gsArr m.Value.ReturnType)
                    let info = 
                        {
                            IsStatic = false
                            Modifiers = Modifiers.None
                            IsAbstract = false
                            Kind = k
                            FuncKind = FuncKind.Normal
                        }
                    ClassMethod(info, n, args, None, None, signature |> addGenerics (getGenerics igen gc)) |> Some   
                ) |> List.ofSeq
            let imems =
                if typ = Definitions.SeqType then
                    imems @ [ iteratorMethod None gsArr (TypeParameter 0) ]
                else imems

            let extends =
                if output = O.JavaScript then [] else
                i.Extends |> List.map typeTranslator.TSInterfaceTypeOfConcrete |> List.filter isDeclaredType

            addStatement <| export true (
                Interface(classId, extends, imems, gen)
            )

    for typ in orderedTypes do
        match current.Classes.TryFind(typ) with
        | None -> ()
        | Some (a, ct, None) -> 
            if output <> O.JavaScript then
                let cgen = List.init typ.Value.GenericLength (fun _ -> M.GenericParam.None)
                packageClass typ a ct { M.ClassInfo.None with Generics = cgen }
        | Some (a, ct, Some c) ->
            packageClass typ a ct c

        match current.Interfaces.TryFind(typ) with
        | Some i ->
            packageInterface typ i
        | None -> ()

    if output <> O.TypeScriptDeclaration then
        match content with
        | Bundle(_, (OptionalEntryPoint | RequiredEntryPoint | WorkerBundle _ | LibraryBundle), Some ep) ->
            statements.Add (bodyTransformer([||]).TransformStatement(ep))
        | Bundle(_, (RequiredEntryPoint | WorkerBundle _), None) ->
            failwith "Missing entry point or export. Add SPAEntryPoint attribute to a static method without arguments, or JavaScriptExport on types/methods to expose them."
        | _ -> ()
        
    if not isSingleType && output <> O.JavaScript then
        for KeyValue(ta, i) in bundleTypeRefs do
            if not (declaredBundleTypes.Contains i) then
                // a union or case type of a module whose class the bundle does not contain
                let genericCount =
                    match ta.Module with
                    | DotNetType m ->
                        System.Text.RegularExpressions.Regex.Matches(m.TypeName, "`([0-9]+)") |> Seq.cast<System.Text.RegularExpressions.Match> |> Seq.sumBy (fun g -> int g.Groups[1].Value)
                    | _ -> 0
                statements.Add(Alias(i, List.init genericCount TSType.Param, TSType.Any))

    if statements.Count = 0 then 
        {
            Statements = []
            BundleExports = bundleExports 
            Imports = Seq.empty
            BaseClass = None
            HasStaticConstructor = false
        }
    else
        if jsUsed.Count > 0 then
            let namedImports = 
                jsUsed |> Seq.map (fun n -> n, Id.New(n, str = true)) |> List.ofSeq
            declarations.Add(Import(None, None, namedImports, ""))

        let isSPABundleType =
            match content with
            | Bundle (_, (OptionalEntryPoint | RequiredEntryPoint), _) -> true
            | _ -> false

        let isWorkerBundle, isWorkerInBundleOutput =
            match content with
            | Bundle (_, WorkerBundle inBundleOutput, _) -> true, inBundleOutput
            | _ -> false, false

        for KeyValue(m, i) in imports do
            if not (currentScope.Contains(m)) then
                let defaultImport =
                    match i.TryGetValue("default") with
                    | true, d -> Some d
                    | _ -> None
                let fullImport =
                    match i.TryGetValue("*") with
                    | true, f -> Some f
                    | _ -> None
                let namedImports =
                    i |> Seq.choose (fun (KeyValue(n, i)) ->
                        if n = "default" || n = "*" then
                            None
                        else
                            Some (n, i)
                    )
                    |> List.ofSeq
                let fromModule =
                    let asm = m.Assembly
                    let file = m.FileName                        
                    if asm = "" then
                        file
                    // .ts and .d.ts output name the generated modules without an extension
                    // an import without extension in .ts output is a declaration file (.d.ts) of a binding,
                    // unpacked next to the scripts
                    elif output = O.TypeScriptDeclaration || generatedModules.Contains m
                        || (output = O.TypeScript && System.IO.Path.GetExtension(file) = "") || file.EndsWith(".js") || file.EndsWith(".mjs") || file.EndsWith(".cjs") || file.EndsWith(".ts") || file.EndsWith(".jsx") || file.EndsWith(".tsx") then
                        if isWorkerBundle then
                            if asm = asmName then
                                "../" + file
                            else
                                "../" + asm + "/" + file  
                        else
                            if isSPABundleType then
                                if asm = asmName then
                                    "./" + file  
                                else
                                    "./" + asm + "/" + file  
                            elif flattened || asm = asmName then
                                "./" + file  
                            else
                                "../" + asm + "/" + file  
                    else
                        // In a bundle output folder, extra.files of the current project are at the root,
                        // and resources of referenced assemblies are in a folder named after the assembly
                        if isWorkerBundle then
                            if isWorkerInBundleOutput then
                                if asm = asmName then
                                    "../" + file
                                else
                                    "../" + asm + "/" + file
                            else
                                "../../../Content/WebSharper/" + asm + "/" + file
                        else
                            if isSPABundleType then
                                if asm = asmName then
                                    "./" + file
                                else
                                    "./" + asm + "/" + file
                            // npm-facing output, FrontEnd.UnpackLibraryCode writes the files next to the modules
                            elif flattened && asmName = "" then
                                "./" + file
                            elif flattened then
                                "../../Content/WebSharper/" + asm + "/" + file  
                            else
                                "../../../Content/WebSharper/" + asm + "/" + file  
                        
                declarations.Add(Import(defaultImport, fullImport, namedImports, fromModule))
        {
            Statements = List.ofSeq (Seq.concat [ declarations; statements ])
            BundleExports = bundleExports
            Imports = imports.Keys
            BaseClass = baseClass
            HasStaticConstructor = hasStaticConstructor
        }

let makeFileName (typ: TypeDefinition) =
    typ.Value.FullName.Replace('+', '.')

let analyzeLazyClasses ext asmName (pkgs: ResizeArray<string * TypeDefinition * PackageTypeResults>) =
    
    let pkgLookup = Dictionary()
    pkgs |> Seq.iteri (fun i (fn, td, pkg) ->
        let m = { Assembly = td.Value.Assembly; FileName = makeFileName td + ext }
        pkgLookup.Add(m, i) 
    )
    
    let pkgLookupByType = Dictionary()
    pkgs |> Seq.iteri (fun i (fn, td, pkg) ->
        pkgLookupByType.Add(td, i) 
    )
    
    // modules of proxies are imported by the assembly that contains the proxy, not that of the .NET type
    let pkgLookupByModule = Dictionary()
    pkgs |> Seq.iteri (fun i (fn, td, pkg) ->
        pkgLookupByModule.[makeFileName td + ext] <- i
    )

    let pkgsToProcess =  HashSet()
    pkgs |> Seq.iteri (fun i _ ->
        pkgsToProcess.Add(i) |> ignore 
    )

    let neededLazy = HashSet()
    let rec processPkg (i: int) =
        pkgsToProcess.Remove(i) |> ignore
        
        let fn, td, pkg = pkgs.[i]
        let baseNeedsLazy() =
            match pkg.BaseClass with
            | Some bc ->
                match pkgLookupByType.TryGetValue bc with
                | true, j -> 
                    if pkgsToProcess.Contains j then
                        processPkg j
                    neededLazy.Contains j
                | _ -> false
            | _ -> false
        let hasCircularDeps() =
            let deps = HashSet()
            let mutable circularDepFound = false
            let rec visitImport imp =
                match pkgLookup.TryGetValue imp with
                | true, j ->
                    if i = j then
                        circularDepFound <- true
                    else
                        if deps.Add j then
                            let _, _, pkgj = pkgs.[j]
                            for imp in pkgj.Imports do
                                if not circularDepFound then
                                    visitImport imp
                | _ -> ()
            for imp in pkg.Imports do
                if not circularDepFound then
                    visitImport imp
            circularDepFound
        // The module of the base class imports this one: if it is loaded first, it is not evaluated yet when
        // this class is defined. (Proxies are not covered by the check above.)
        let isImportedByBase() =
            match pkg.BaseClass with
            | Some bc ->
                match pkgLookupByType.TryGetValue bc with
                | true, j ->
                    let visited = HashSet()
                    let rec reaches j =
                        j = i || (
                            visited.Add j
                            && (
                                let _, _, pkgj = pkgs.[j]
                                pkgj.Imports |> Seq.exists (fun imp ->
                                    imp.Assembly = asmName
                                    && (
                                        match pkgLookupByModule.TryGetValue imp.FileName with
                                        | true, k -> reaches k
                                        | _ -> false
                                    )
                                )
                            )
                        )
                    reaches j
                | _ -> false
            | _ -> false
        let needsLazy = pkg.HasStaticConstructor || baseNeedsLazy() || hasCircularDeps() || isImportedByBase()
        if needsLazy then
            neededLazy.Add(i) |> ignore
        let tr = LazyClassTransformer(needsLazy)
        let trPkg =
            { pkg with
                Statements = pkg.Statements |> List.map tr.TransformStatement
            }
        pkgs.[i] <- fn, td, trPkg
    while pkgsToProcess.Count > 0 do
        let i = (pkgsToProcess |> Seq.head)
        processPkg i

let jsInteropClasses =
    let coreTyp t =
        TypeDefinition{
            Assembly = "WebSharper.Core"
            FullName = t
        }
    [
        yield coreTyp "WebSharper.JavaScript.Optional`1"
        yield coreTyp "WebSharper.JavaScript.ItemOrArray`1"
        for i = 1 to 7 do
            yield coreTyp ("WebSharper.JavaScript.Union`" + string i)
    ]

/// Creates the modules of an assembly, with the files that each one imports.
/// `factories`, `untrimmed`: see packageTypeWith
let packageAssemblyWithImports factories output (untrimmed: M.Info) (refMeta: M.Info) (current: M.Info) asmName flattened entryPoint entryPointStyle =
    let packageType output = packageTypeWith factories output untrimmed
    let pkgs = ResizeArray()
    let classes = HashSet(current.Classes.Keys)
    let pkgTyp (typ: TypeDefinition) =
        let pkg = packageType output refMeta current asmName flattened (SingleType typ)
        if not (List.isEmpty pkg.Statements) then
            pkgs.Add(makeFileName typ, typ, pkg)
    for typ in jsInteropClasses do
        classes.Remove(typ) |> ignore
    for typ in current.Interfaces.Keys do
        classes.Remove(typ) |> ignore
        pkgTyp typ
    for typ in classes do
        pkgTyp typ
    if Option.isSome entryPoint then
        let epTyp = TypeDefinition { Assembly = asmName; FullName = "$EntryPoint" }     
        let pkg = packageType output refMeta current asmName flattened (Bundle ([| epTyp |], entryPointStyle, entryPoint))
        pkgs.Add("$EntryPoint", epTyp, pkg)
    if output <> O.TypeScriptDeclaration then
        let ext = 
            match output with
            | O.JavaScript -> ".js"
            | _ -> ""
        analyzeLazyClasses ext asmName pkgs
    pkgs |> Seq.map (fun (fn, _, pkg) -> fn, pkg.Statements, List.ofSeq pkg.Imports) |> Array.ofSeq

let packageAssemblyWith factories output refMeta current asmName flattened entryPoint entryPointStyle =
    packageAssemblyWithImports factories output current refMeta current asmName flattened entryPoint entryPointStyle
    |> Array.map (fun (fn, statements, _) -> fn, statements)

/// TypeScript and declaration output get constructor factories, see packageTypeWith
let packageAssembly output refMeta current asmName flattened entryPoint entryPointStyle =
    packageAssemblyWith (output <> O.JavaScript) output refMeta current asmName flattened entryPoint entryPointStyle

let packageType output refMeta current asmName flattened content =
    packageTypeWith (output <> O.JavaScript) output current refMeta current asmName flattened content

/// `current` is the part of `untrimmed` that is in the bundle
let bundleAssembly output (untrimmed: M.Info) (current: M.Info) asmName entryPoint entryPointStyle =
    let types =
        Seq.append current.Interfaces.Keys current.Classes.Keys
        |> Seq.distinct
        |> Array.ofSeq

    let pkg = packageTypeWith (output <> O.JavaScript) output untrimmed current current asmName false (Bundle (types, entryPointStyle, entryPoint))
    pkg.Statements

let getImportedModules (pkg: Statement list) =
    pkg
    |> Seq.choose (
        function
        | Import(_, _, _, m) -> Some m
        | _ -> None
    )
    |> Seq.distinct
    |> Seq.toList

let addLoadedModules (urls: string list) scriptBase isExtraBundle (pkg: Statement list) =
    let runtime = Id.New("Runtime")
    let loadScript = Id.New("LoadScript")
        
    if isExtraBundle then
        [
            if List.isEmpty urls then
                Import (Some runtime, None, [], "../WebSharper.Core.JavaScript/Runtime.js")
            else
                Import (Some runtime, None, ["LoadScript", loadScript], "../WebSharper.Core.JavaScript/Runtime.js")
            ExprStatement(ItemSet(Var runtime, Value (String "ScriptBasePath"), Value (String scriptBase)))         
            ExprStatement(ItemSet(Var runtime, Value (String "ScriptSkipAssemblyDir"), Value (Bool true)))
            for url in urls do 
                ExprStatement(ApplAny(Var loadScript, [ Value (String ("../" + url)) ]))
            yield! pkg
        ]
    else
        [
            if List.isEmpty urls then
                Import (Some runtime, None, [], "./WebSharper.Core.JavaScript/Runtime.js")
            else
                Import (Some runtime, None, ["LoadScript", loadScript], "./WebSharper.Core.JavaScript/Runtime.js")
            ExprStatement(ItemSet(Var runtime, Value (String "ScriptBasePath"), Value (String scriptBase)))         
            for url in urls do 
                ExprStatement(ApplAny(Var loadScript, [ Value (String url) ]))
            yield! pkg
        ]

let transformProgramWithJSX output pref statements =
    statements |> JavaScriptWriter.transformProgram output pref

let programToString pref (getWriter: unit -> WebSharper.Core.JavaScript.Writer.CodeWriter) program isJSX =
    let writer = getWriter()
    WebSharper.Core.JavaScript.Writer.WriteProgram pref writer program
    writer.GetCodeFile(), writer.GetMapFile(), isJSX

let packageEntryPointReexport (runtimeMeta: M.Info) =

    let allBundleContent = ResizeArray()
    let addresses = ResizeArray()

    for qi in runtimeMeta.Quotations.Values do
        allBundleContent.Add(qi.TypeDefinition, Some qi.Method)
    
    for KeyValue((td, m), _) in runtimeMeta.QuotedMethods do
        allBundleContent.Add(td, Some m)

    for wc in runtimeMeta.WebControls do
        allBundleContent.Add(wc.Key.TypeDefinition, None)

    for td, m in allBundleContent do
        match runtimeMeta.Classes.TryFind td with
        | Some (addr, _, Some cls) ->
            match m with 
            | Some m ->
                match cls.Methods.TryFind m with
                | Some mi -> 
                    match mi.CompiledForm with
                    | M.Static (name, _, _) -> addresses.Add(addr)
                    | M.Func (name, _) -> addresses.Add(addr.Func(name))
                    | M.GlobalFunc (faddr, _) -> addresses.Add(faddr) 
                    | _ -> ()
                | _ -> ()
            | _ ->
                addresses.Add(addr)
        | _ -> ()

    let addressMap = Dictionary()

    addressMap.Add("Runtime", Address.RuntimeAddr [ "default" ])

    for a in Seq.distinct addresses do
        addressMap |> Resolve.getRenamedInDict a.Address.Head a |> ignore

    let revAddressMap = addressMap |> Dict.swap

    let finalAddrMap = Dictionary()

    let rootJs =
        revAddressMap |> Seq.groupBy (fun kv -> kv.Key.Module)
        |> Seq.map (fun (m, addrs) ->
            let namedImports = ResizeArray()
            for KeyValue(a, n) in addrs do
                match a.Address |> List.rev |> List.head with
                | "default" -> 
                    let newName = 
                        match m with
                        | JavaScriptModule m -> 
                            Path.GetFileNameWithoutExtension(m.FileName).Replace('.', '_').Replace('`', '_')
                        | DotNetType m -> 
                            (m.TypeName.Split([| '/'; '.' |]) |> Array.last).Split('`') |> Array.head
                        | _ -> "x"
                    let x = Id.New newName
                    namedImports.Add("default", x)
                    finalAddrMap.Add(a, x)
                | i ->
                    let x = Id.New n
                    namedImports.Add(i, x)   
                    finalAddrMap.Add(a, x)
            let moduleName =
                match m with
                | JavaScriptModule m ->
                    "../" + m.Assembly + "/" + m.FileName
                | DotNetType m -> 
                    "../" + m.Assembly + "/" + m.TypeName + ".js"
                | _ -> ""
            ExportDecl (false, Import(None, None, List.ofSeq namedImports, moduleName))
        )
        |> List.ofSeq
    
    rootJs, finalAddrMap

let packageLibraryBundle (current: M.Info) (jsExport: JsExport list) output =
    let exportTypes = HashSet()
    let exportFunctions = Dictionary()
    for e in jsExport do
        match e with
        | ExportNode (M.TypeNode t | M.ConstructorNode (t, _)) -> 
            exportTypes.Add t |> ignore
        | ExportNode (M.MethodNode (t, m)) -> 
            match current.Classes.TryFind t with
            | Some (_, _, Some c) ->
                match c.Methods.TryFind m with
                | Some mi -> 
                    match mi.CompiledForm with
                    | M.Func _
                    | M.GlobalFunc _ -> 
                        let fs =
                            match exportFunctions.TryGetValue t with
                            | false, _ ->
                                let fs = ResizeArray()
                                exportFunctions.Add(t, fs)
                                fs
                            | true, fs ->
                                fs
                        fs.Add(mi.CompiledForm)
                    | _ ->
                        exportTypes.Add t |> ignore
                | _ -> ()
            | _ -> ()
        | _ -> ()
    let reexports = ResizeArray()
    let getImportName (a: Address) =
        match a.Module with
        | JavaScriptModule m -> 
            Path.GetFileNameWithoutExtension(m.FileName).Replace('.', '_').Replace('`', '_')
        | DotNetType m -> 
            (m.TypeName.Split([| '/'; '.' |]) |> Array.last).Split('`') |> Array.head
        | _ -> "x"
    let getModuleName (a: Address) =
        match a.Module with
        | JavaScriptModule m -> 
            "./" + (if output = O.JavaScript then m.FileName else Path.GetFileNameWithoutExtension(m.FileName))
        | DotNetType m -> 
            "./" + m.TypeName + (if output = O.JavaScript then ".js" else "")
        | _ -> ""
    for t in exportTypes do
        match current.Classes.TryFind t with
        | Some (a, _, Some c) when c.HasWSPrototype ->
            let newName = getImportName a
            let x = Id.New newName
            let moduleName = getModuleName a
            reexports.Add <| ExportDecl (false, Import(None, None, ["default", x], moduleName))
        | _ -> ()
    for KeyValue(t, fs) in exportFunctions do
        match current.Classes.TryFind t with
        | Some (a, _, Some c) ->
            let moduleName = getModuleName a
            let namedImports = 
                fs |> Seq.choose (fun f ->
                    match f with  
                    | M.Func (n, _) ->
                        let x = Id.New n
                        Some (n, x)
                    | _ -> None
                ) |> List.ofSeq
            let newName = getImportName a
            let x = Id.New newName
            reexports.Add <| ExportDecl (false, Import(None, None, namedImports, moduleName))
        | _ -> ()
    
    reexports |> List.ofSeq

module Definitions =
    let iControlBody =
        TypeDefinition {
            Assembly = "WebSharper.StdLib"
            FullName = "WebSharper.IControlBody"
        }
    let domNode = 
        TypeDefinition {
            Assembly = "WebSharper.JavaScript"
            FullName = "WebSharper.JavaScript.Dom.Node"
        }
    let replaceInDom =
        Method {
            MethodName = "ReplaceInDom"
            Parameters = [ NonGenericType domNode ]
            ReturnType = VoidType
            Generics = 0
        }
    let iControl =    
        TypeDefinition {
            Assembly = "WebSharper.StdLib"
            FullName = "WebSharper.IControl"
        }
    let getBody =
        Method {
            MethodName = "get_Body"
            Parameters = []
            ReturnType = ConcreteType (NonGeneric iControlBody)
            Generics = 0
        } 
    let iInitializer =
        TypeDefinition {
            Assembly = "WebSharper.StdLib"
            FullName = "WebSharper.IInitializer"
        }
    let preInitialize =
        Method {
            MethodName = "PreInitialize"
            Parameters = [ NonGenericType Definitions.String ]
            ReturnType = VoidType
            Generics = 0
        }
    let initialize =
        Method {
            MethodName = "Initialize"
            Parameters = [ NonGenericType Definitions.String ]
            ReturnType = VoidType
            Generics = 0
        }
    let postInitialize =
        Method {
            MethodName = "PostInitialize"
            Parameters = [ NonGenericType Definitions.String ]
            ReturnType = VoidType
            Generics = 0
        }

let pageInitDependencies =
    [
        M.AbstractMethodNode (Definitions.iControlBody, Definitions.replaceInDom)
        M.AbstractMethodNode (Definitions.iControl, Definitions.getBody)
        M.AbstractMethodNode (Definitions.iInitializer, Definitions.preInitialize)
        M.AbstractMethodNode (Definitions.iInitializer, Definitions.initialize)
        M.AbstractMethodNode (Definitions.iInitializer, Definitions.postInitialize)
    ]

/// The Body getter of a web control class, or that of its nearest base class defining it: the page calls it to render
/// the control, no client-side code refers to it.
let rec private webControlBody (meta: M.Info) (td: TypeDefinition) =
    match meta.Classes.TryGetValue td with
    | true, (_, _, Some cls) ->
        if cls.Methods.ContainsKey Definitions.getBody then Some (M.MethodNode (td, Definitions.getBody))
        else cls.BaseClass |> Option.bind (fun b -> webControlBody meta b.Entity)
    | _ -> None

/// The prebundles of a sitelet: their names and functions packaging them, which only read
/// the metadata and the graph, so they can run in parallel.
let entryPointBundles (runtimeMeta: M.Info) (graph: DependencyGraph.Graph) asmName output =

    let all = ResizeArray()
    let addToAll = ResizeArray()
    let bundles = Dictionary()
    bundles.Add("all", all) 

    let addToBundles (names: string list) item =
        if List.isEmpty names then
            addToAll.Add(item)
        else
            all.Add(item)
            for n in names do
                match bundles.TryFind(n) with
                | None -> 
                    let b = ResizeArray()
                    b.Add(item)
                    bundles.Add(n, b)
                | Some b ->
                    b.Add(item)

    for qi in runtimeMeta.Quotations.Values do
        (qi.TypeDefinition, qi.Method) |> addToBundles qi.PreBundles
    
    for qm in runtimeMeta.QuotedMethods do
        qm.Key |> addToBundles qm.Value

    for wc in runtimeMeta.WebControls do
        (wc.Key.TypeDefinition, Definitions.getBody) |> addToBundles wc.Value    

    for item in addToAll do
        for b in bundles.Values do
            b.Add(item)

    let package (b: KeyValuePair<string, ResizeArray<TypeDefinition * Method>>) () =
        let nodes =
            seq {
                yield! pageInitDependencies
                for td, m in b.Value do
                    if m = Definitions.getBody then
                        yield M.TypeNode td
                        yield! Option.toList (webControlBody runtimeMeta td)
                    else
                        yield M.MethodNode (td, m)    
            }
            |> graph.GetDependencies
         
        let trimmed = trimMetadata runtimeMeta nodes 

        let types =
            Seq.append trimmed.Interfaces.Keys trimmed.Classes.Keys
            |> Seq.distinct
            |> Array.ofSeq

        let exportedTypes = Dictionary<TypeDefinition, ISet<Method>>()
        for td, m in b.Value do
            if m = Definitions.getBody then    
                exportedTypes[td] <- null
            else
                match exportedTypes.TryGetValue(td) with
                | true, s -> s.Add(m) |> ignore
                | false, _ ->
                    let s = HashSet()
                    s.Add(m) |> ignore
                    exportedTypes.Add(td, s)

        let pkg = packageTypeWith (output <> O.JavaScript) output runtimeMeta trimmed trimmed asmName false (Bundle (types, SiteletBundle exportedTypes, None))
        pkg.Statements, pkg.BundleExports

    [| for b in bundles -> b.Key, package b |]

let packageEntryPoint (runtimeMeta: M.Info) (graph: DependencyGraph.Graph) asmName output =
    entryPointBundles runtimeMeta graph asmName output |> Array.map (fun (name, package) -> name, package ())

let getTrimmedGraph (meta: M.Info) (graph: DependencyGraph.Graph) =
    let nodes = HashSet() 
    nodes.UnionWith(pageInitDependencies)
    for qi in meta.Quotations.Values do
        nodes.Add(M.MethodNode (qi.TypeDefinition, qi.Method)) |> ignore
    for t, m in meta.QuotedMethods.Keys do
        nodes.Add(M.MethodNode (t, m)) |> ignore
    for t in meta.WebControls.Keys do
        let rec addWithGenerics t =
            match t with 
            | AST.ConcreteType ct ->
                nodes.Add(M.TypeNode ct.Entity) |> ignore
                webControlBody meta ct.Entity |> Option.iter (nodes.Add >> ignore)
                for p in ct.Generics do
                    addWithGenerics p
            | _ -> ()
        addWithGenerics t
    // the runtime only looks up resources in the graph
    graph.GetResourceTrimmedData(nodes)
