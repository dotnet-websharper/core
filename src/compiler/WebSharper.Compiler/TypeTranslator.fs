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
module WebSharper.Compiler.TypeTranslator

open WebSharper.Core
open WebSharper.Core.AST
open WebSharper.Core.Metadata

type LookupTypeResult =
    | Class of Address * CustomTypeInfo * option<ClassInfo>
    | Interface of InterfaceInfo
    | Unknown

/// Name of the TypeScript type alias declared for an F# union: the union's own name, unless the declaration would
/// shadow a standard library type in the module (a union named Node or Error).
let UnionTypeName (unionName: string) =
    if StandardLibNames.Set.Contains unionName then unionName + "_T" else unionName

/// Name of the TypeScript interface declared for an F# union case. A case named like the union, or like a standard
/// library type that the declaration would shadow in the module, gets the union name as a prefix.
let UnionCaseTypeName (unionName: string) (caseName: string) =
    if caseName = unionName || StandardLibNames.Set.Contains caseName then
        unionName + "_" + caseName
    else
        caseName

let CustomTranslations: IDictionary<TypeDefinition, list<TSType> -> TSType> =
    let (|Last|_|) l =
        match List.rev l with
        | l :: r -> Some (List.rev r, l)
        | _ -> None

    let jsTyp t =
        TypeDefinition{
            Assembly = "WebSharper.JavaScript"
            FullName = t
        }
    let coreTyp t =
        TypeDefinition{
            Assembly = "WebSharper.Core"
            FullName = t
        }
    let fscoreTyp t =
        TypeDefinition{
            Assembly = "FSharp.Core"
            FullName = t
        }
    let corlibTyp t =
        TypeDefinition{
            Assembly = "netstandard"
            FullName = t
        }
    let inv() =
        invalidOp "unexpected type arguments for JS interop type"
    let nonOptional a = a |> List.map (fun a -> a, false)
    dict [
        yield jsTyp "WebSharper.JavaScript.Object`1", (List.head >> TSType.ObjectOf) 
        yield coreTyp "WebSharper.JavaScript.Optional`1", List.head
        yield coreTyp "WebSharper.JavaScript.Optional`1+Undefined", List.head
        yield coreTyp "WebSharper.JavaScript.Optional`1+Defined", List.head
        yield corlibTyp "System.Nullable`1", List.head
        yield Definitions.Dynamic, fun _ -> TSType.Any
        yield fscoreTyp "Microsoft.FSharp.Core.FSharpRef`1", TSType.Tuple  
        yield fscoreTyp "Microsoft.FSharp.Control.FSharpAsyncReplyChannel`1",
            function
            | [t] -> TSType.Function(None, [t, false], None, TSType.Void)
            | _ -> inv()
        for i = 1 to 7 do
            yield coreTyp ("WebSharper.JavaScript.Union`" + string i), TSType.Union
            for j = 1 to i do
                yield coreTyp (sprintf "WebSharper.JavaScript.Union`%d+Union%dOf%d" i j i), (List.item (j - 1))
        yield coreTyp "WebSharper.JavaScript.FuncWithArgs`2",
            function 
            | [ TSType.ArrayOf e; r ] -> TSType.Function(None, [], Some e, r)
            | [ TSType.Tuple a; r ] -> TSType.Lambda(a, r)
            | _ -> inv()
        yield coreTyp "WebSharper.JavaScript.FuncWithThis`2",
            function
            | [ t; TSType.Function(_, a, e, r) ] -> TSType.Function(Some t, a, e, r) 
            | _ -> inv()
        yield coreTyp "WebSharper.JavaScript.FuncWithOnlyThis`2", 
            function
            | [ t; r ] -> TSType.Function(Some t, [], None, r) 
            | _ -> inv()
        yield coreTyp "WebSharper.JavaScript.FuncWithArgsRest`2", 
            function
            | [ TSType.Tuple a; e; r ] -> TSType.Function(None, nonOptional a, Some e, r) 
            | _ -> inv()
        for i = 0 to 6 do
            yield coreTyp ("WebSharper.JavaScript.FuncWithRest`" + string (i + 2)), 
                function
                | Last (Last (a, e), r) -> TSType.Function(None, nonOptional a, Some e, r) 
                | _ -> inv()
            yield coreTyp ("WebSharper.JavaScript.ThisAction`" + string (i + 1)), 
                function
                | t :: a -> TSType.Function(Some t, nonOptional a, None, TSType.Void) 
                | _ -> inv()
            yield coreTyp ("WebSharper.JavaScript.ThisFunc`" + string (i + 2)), 
                function
                | t :: Last (a, r) -> TSType.Function(Some t, nonOptional a, None, r) 
                | _ -> inv()
            yield coreTyp ("WebSharper.JavaScript.ParamsAction`" + string (i + 1)), 
                function
                | Last (a, e) -> TSType.Function(None, nonOptional a, Some e, TSType.Void) 
                | _ -> inv()
            yield coreTyp ("WebSharper.JavaScript.ParamsFunc`" + string (i + 2)), 
                function
                | Last (Last (a, e), r) -> TSType.Function(None, nonOptional a, Some e, r) 
                | _ -> inv()
            yield coreTyp ("WebSharper.JavaScript.ThisParamsAction`" + string (i + 2)), 
                function
                | t :: Last (a, e) -> TSType.Function(Some t, nonOptional a, Some e, TSType.Void) 
                | _ -> inv()
            yield coreTyp ("WebSharper.JavaScript.ThisParamsFunc`" + string (i + 3)), 
                function
                | t :: Last (Last (a, e), r) -> TSType.Function(Some t, nonOptional a, Some e, r) 
                | _ -> inv()
    ]

/// A field of an F# anonymous record, or of a record with `[<OptionalField>]`, as a type literal member:
/// a field of option type holds the value itself, and is left out of the object when it is None.
/// The `?` marking an optional member is part of the name, which the writer prints as is.
let OptionalFieldMember (name: string) (t: Type) (tsTypeOf: Type -> TSType) =
    match t with
    | ConcreteType { Generics = [ v ] } when t.IsOptional ->
        name + "?", MemberKind.Simple, tsTypeOf v
    | _ ->
        name, MemberKind.Simple, tsTypeOf t

/// A class with no prototype and only inlined members has no declaration in its module: it is represented by
/// other JavaScript values (as a proxy of a .NET type often is), its TypeScript type is unknown without a [<Type>].
let HasNoDeclaration (a: Address) (ct: CustomTypeInfo) (c: ClassInfo) =
    let isInline (f: CompiledMember) = match f with Inline _ | Macro _ -> true | _ -> false
    match a.Module, ct with
    | DotNetType _, NotCustomType ->
        not c.HasWSPrototype && Option.isNone c.Type && Option.isNone c.StaticConstructor && c.Fields.Count = 0
        && c.Methods.Values |> Seq.forall (fun m -> isInline m.CompiledForm)
        && c.Constructors.Values |> Seq.forall (fun m -> isInline m.CompiledForm)
    | _ -> false

let ByRefAddress =Address.TypeDefaultExport { Assembly = "WebSharper.StdLib"; TypeName = "WebSharper.ByRef`1" }
let InRefAddress = Address.TypeDefaultExport { Assembly = "WebSharper.StdLib"; TypeName = "WebSharper.InRef`1" }
let OutRefAddress = Address.TypeDefaultExport { Assembly = "WebSharper.StdLib"; TypeName = "WebSharper.OutRef`1" }

/// JavaScript values that are compared and equated without IComparable/IEquatable members
let PrimitivesWithInterfaces =
    [ TSType.Number; TSType.String; TSType.Boolean; TSType.Named [ "bigint" ]; TSType.Named [ "Date" ] ]

type TypeTranslator(lookupType: TypeDefinition -> LookupTypeResult, ?tsTypeOfAddress) =
    let defaultTsTypeOfAddress (a: Address) =
        let t = a.Address |> List.rev
        match a.Module with
        | StandardLibrary
        | ImportedFile _ -> TSType.Named t
        | JavaScriptModule _ 
        | DotNetType _ 
        | NpmPackage _ -> TSType.Importing a
        | ImportedModule _ -> failwith "Unexpected: ImportedModule in TypeTranslator"

    let tsTypeOfAddress = defaultArg tsTypeOfAddress defaultTsTypeOfAddress

    let mappedTypes = Dictionary()

    //let cleanName (s: string) = s.Replace('.', '_').Replace('+', '_').Replace('`', '_')

    member this.TSTypeOfDef(t: TypeDefinition) =
        match mappedTypes.TryGetValue t with
        | true, tt -> tt
        | _ ->
            let lookup = lookupType t
            let res =
                match lookup with
                | Class (_, (FSharpUnionInfo _), Some c) when Option.isSome c.Type ->
                    // a [<Type>] on a union represented by other JavaScript values, e.g. an erased single case
                    c.Type.Value.ResolveAddress(tsTypeOfAddress)
                | Class (a, (FSharpUnionInfo _), _) ->
                    // the union type alias, a named export; the class of a union with members is the default export.
                    // A union without JavaScript annotation has no class info until it is first used, it is declared the same.
                    let className = (t.Value.FullName.Split([|'.';'+'|]) |> Array.last).Split('`') |> Array.head
                    tsTypeOfAddress { a with Address = [ UnionTypeName className ] }
                | Class (a, (FSharpUnionCaseInfo _), _) ->
                    let unionCaseTypeName = (t.Value.FullName.Split([|'.';|]) |> Array.last).Split('`') |> Array.head
                    let unionName = unionCaseTypeName.Split('+') |> Array.head
                    let unionCaseName = unionCaseTypeName.Split('+') |> Array.last
                    TSType.Intersection [
                        tsTypeOfAddress { a with Address = [ UnionTypeName unionName ] }
                        tsTypeOfAddress { a with Address = [ UnionCaseTypeName unionName unionCaseName ] }
                    ]
                | Class (_, EnumInfo t, _) ->
                    // enums are their underlying number type in JavaScript, they have no module of their own
                    this.TSTypeOfDef t
                | Class (a, ct, Some c) when HasNoDeclaration a ct c ->
                    TSType.Any
                | Class (a, _, Some c) ->
                    match c.Type with
                    | Some t -> t.ResolveAddress(tsTypeOfAddress)
                    | _ -> tsTypeOfAddress a
                | Class (_, DelegateInfo i, None) ->
                    TSType.LambdaWithOpt(i.DelegateArgs |> List.map (fun (t, d) -> this.TSTypeOf t, Option.isSome d), this.TSTypeOf i.ReturnType)
                | Class (_, (FSharpRecordInfo r), None) ->
                    TSType.TypeLiteral (r |> List.map (fun f ->
                        if f.Optional then
                            OptionalFieldMember f.JSName f.RecordFieldType this.TSTypeOf
                        else
                            f.JSName, MemberKind.Simple, this.TSTypeOf f.RecordFieldType
                    ))
                | Interface i ->
                    // a [<Type>] (WithTSType in WIG) names the TypeScript type
                    match i.Type with
                    | Some t -> t.ResolveAddress(tsTypeOfAddress)
                    | _ -> tsTypeOfAddress i.Address
                | _ -> TSType.Any
            let res =
                match t.Value.FullName, res with
                | _, TSType.Any -> res
                | ("System.IComparable" | "System.IComparable`1" | "System.IEquatable`1"), _ ->
                    // numbers, strings, booleans and dates are compared without the interface members
                    let it = if t.Value.FullName.EndsWith "`1" then TSType.Generic(res, [ TSType.Param 0 ]) else res
                    TSType.Union (it :: PrimitivesWithInterfaces)
                | _ -> res
            // a type the compilation does not know yet (a record or union without JavaScript annotation
            // is added when first used) can get its TypeScript type later
            match lookup with
            | Unknown -> ()
            | _ -> mappedTypes.Add(t, res)
            res

    /// The interface itself, without the primitive types that are also accepted for IComparable and IEquatable,
    /// for `implements` and `extends`
    member this.TSInterfaceTypeOfConcrete (t: Concrete<TypeDefinition>) =
        match this.TSTypeOfConcrete t with
        | TSType.Union (i :: rest) when rest = PrimitivesWithInterfaces -> i
        | i -> i

    member this.TSTypeOfConcrete (t: Concrete<TypeDefinition>) =
        let e = t.Entity
        let gen = t.Generics |> List.map this.TSTypeOf
        match CustomTranslations.TryGetValue e with
        | true, f -> 
            try f gen
            with _ ->
                failwithf "Incorrect usage of JavaScript interop type %O" (ConcreteType t)
        | _ ->
        match lookupType e with
        | Class (_, FSharpAnonRecordInfo names, _) when names.Length = gen.Length ->
            // an F# anonymous record is a plain object, its type arguments are the field types
            TSType.TypeLiteral (List.map2 (fun n (g: Type) -> OptionalFieldMember n g this.TSTypeOf) names t.Generics)
        | _ ->
        let td = this.TSTypeOfDef e
        match gen with
        | [] -> td
        | _ -> 
            match td with
            | TSType.Importing _
            | TSType.Imported _
            | TSType.Named _ ->
                TSType.Generic(td, gen)
            | _ ->
                td.SubstituteGenerics (Array.ofList gen)

    member this.TSTypeOf (t: Type) =
        match t with 
        | ConcreteType t -> this.TSTypeOfConcrete t
        | ArrayType (t, a) -> 
            match a with
            | 1 -> TSType.ArrayOf (this.TSTypeOf t)
            | 2 -> TSType.ArrayOf (TSType.ArrayOf (this.TSTypeOf t))
            | _ -> failwith "only 1 and 2-dim arrays are supported"
        | TupleType (ts, _) -> TSType.Tuple (ts |> List.map (this.TSTypeOf))
        | FSharpFuncType (a, r) -> 
            match a with
            | VoidType ->
                // called with or without the unit argument
                TSType.LambdaWithOpt([ TSType.Void, true ], this.TSTypeOf r)
            | _ -> TSType.Lambda([ this.TSTypeOf a ], this.TSTypeOf r)
        | ByRefType t -> 
            TSType.Generic (tsTypeOfAddress ByRefAddress, [this.TSTypeOf t])
        | VoidType -> TSType.Void
        | TypeParameter i 
        | StaticTypeParameter i -> 
            TSType.Param i
        | LocalTypeParameter _ -> TSType.Any
        | TSType t -> t.ResolveAddress(tsTypeOfAddress)
