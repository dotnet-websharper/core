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

[<AutoOpen>]
module WebSharper.Core.AST.ASTHelpers

open WebSharper.Core

/// Constructs a Concrete<'T> instance
let Generic e g =
    {
        Entity = e
        Generics = g
    }

/// Constructs a Concrete<'T> instance with empty type argument list
let NonGeneric e =
    {
        Entity = e
        Generics = []
    }

/// Constructs a ConcreteType case
let GenericType td g = ConcreteType (Generic td g)

/// Constructs a ConcreteType case with empty type argument list
let NonGenericType td = ConcreteType (NonGeneric td)

/// Constructs a ConcreteType with fully unresolved generics for the type.
let DefaultGenericType td = GenericType td (List.init td.Value.GenericLength TypeParameter)

/// Checks whether a type is or contains an anonymous record type.
let TypeHasAnonRecord (tryGetAnonRecordFields: TypeDefinition -> string list option) typ =
    let rec hasAnonRecord typ =
        match typ with
        | ConcreteType t ->
            Option.isSome (tryGetAnonRecordFields t.Entity)
            || List.exists hasAnonRecord t.Generics
        | ArrayType (t, _) ->
            hasAnonRecord t
        | TupleType (ts, _) ->
            List.exists hasAnonRecord ts
        | FSharpFuncType (a, r) ->
            hasAnonRecord a || hasAnonRecord r
        | ByRefType t ->
            hasAnonRecord t
        | _ -> false
    hasAnonRecord typ

/// Checks whether a method signature contains an anonymous record type.
let MethodHasAnonRecord tryGetAnonRecordFields (meth: Method) =
    let meth = meth.Value
    List.exists (TypeHasAnonRecord tryGetAnonRecordFields) meth.Parameters
    || TypeHasAnonRecord tryGetAnonRecordFields meth.ReturnType

/// Compares types exactly, except anonymous record types can match by sorted field names.
let TypeMatchesAnonRecordShape (tryGetAnonRecordFields: TypeDefinition -> string list option) t1 t2 =
    let rec matches t1 t2 =
        if t1 = t2 then true else
        match t1, t2 with
        | ConcreteType t1, ConcreteType t2 ->
            let genericsMatch =
                t1.Generics.Length = t2.Generics.Length
                && List.forall2 matches t1.Generics t2.Generics
            if not genericsMatch then false else
            match tryGetAnonRecordFields t1.Entity, tryGetAnonRecordFields t2.Entity with
            | Some f1, Some f2 -> f1 = f2
            | _ -> t1.Entity = t2.Entity
        | ArrayType (t1, r1), ArrayType (t2, r2) ->
            r1 = r2 && matches t1 t2
        | TupleType (ts1, s1), TupleType (ts2, s2) ->
            s1 = s2 && ts1.Length = ts2.Length && List.forall2 matches ts1 ts2
        | FSharpFuncType (a1, r1), FSharpFuncType (a2, r2) ->
            matches a1 a2 && matches r1 r2
        | ByRefType t1, ByRefType t2 ->
            matches t1 t2
        | _ -> false
    matches t1 t2

/// Compares methods exactly, except anonymous record types in the signature can match by sorted field names.
let MethodMatchesAnonRecordShape tryGetAnonRecordFields (expected: Method) (candidate: Method) =
    let expected = expected.Value
    let candidate = candidate.Value
    expected.MethodName = candidate.MethodName
    && expected.Generics = candidate.Generics
    && expected.Parameters.Length = candidate.Parameters.Length
    && List.forall2 (TypeMatchesAnonRecordShape tryGetAnonRecordFields) expected.Parameters candidate.Parameters
    && TypeMatchesAnonRecordShape tryGetAnonRecordFields expected.ReturnType candidate.ReturnType

/// Removes wrapping ExprSourcePos case if present from an AST.Expression
let IgnoreExprSourcePos expr =
    match expr with
    | ExprSourcePos (_, e) -> e
    | _ -> expr

let (|IgnoreExprSourcePos|) expr =
    match expr with
    | ExprSourcePos (_, e) -> e
    | _ -> expr

/// Copies wrapping ExprSourcePos case if present to another AST.Expression
let WithSourcePosOfExpr sourceExpr expr =
    match sourceExpr with      
    | ExprSourcePos (pos, _) -> ExprSourcePos (pos, expr)
    | _ -> expr

/// Removes wrapping ExprSourcePos case if present from an AST.Statement
let IgnoreStatementSourcePos expr =
    match expr with
    | StatementSourcePos (_, e) -> e
    | _ -> expr

/// Copies wrapping ExprSourcePos case if present to another AST.Statement
let WithSourcePosOfStatement sourceStatement statement =
    match sourceStatement with      
    | ExprSourcePos (pos, _) -> ExprSourcePos (pos, statement)
    | _ -> statement

/// Creates an AST.Literal value from an object
let ReadLiteral (value: obj) =
    match value with
    | x when obj.ReferenceEquals(x, null) -> Null      
    | :? bool   as x -> Bool   x
    | :? byte   as x -> Byte   x
    | :? char   as x -> Char   x
    | :? double as x -> Double x
    | :? int    as x -> Int    x
    | :? int16  as x -> Int16  x
    | :? int64  as x -> Int64  x
    | :? sbyte  as x -> SByte  x
    | :? single as x -> Single x
    | :? string as x -> String x
    | :? uint16 as x -> UInt16 x
    | :? uint32 as x -> UInt32 x
    | :? uint64 as x -> UInt64 x
    | :? decimal as x -> Decimal x
    | :? (byte[]) as x -> ByteArray x
    | :? (uint16[]) as x -> UInt16Array x
    | _ -> failwithf "Literal value not recognized: %A" value

let private uncheckedOps =
    TypeDefinition {
        Assembly = "FSharp.Core"
        FullName = "Microsoft.FSharp.Core.Operators+Unchecked"
    }

let private defaultOf =
    Method {
        MethodName = "DefaultOf"
        Parameters = []
        ReturnType = TypeParameter 0
        Generics = 1
    }

/// Creates a call to a macro that generates default value for type
let DefaultValueOf (typ : Type) =
    Call(None, NonGeneric uncheckedOps, Generic defaultOf [typ], [])

let IsDefaultValue td meth =
    td = uncheckedOps && meth = defaultOf

let (|DefaultValueOf|_|) expr =
    match IgnoreExprSourcePos expr with
    | Call(None, { Entity = td; Generics = [] }, { Entity = meth; Generics = [ typ ] }, []) when IsDefaultValue td meth -> Some typ
    | _ -> None

/// Combines a list of AST.Statements into a single AST.Statement
let CombineStatements statements =
    let mutable go = true
    let woEmpty =
        statements |> List.filter (fun s -> 
            match IgnoreStatementSourcePos s with
            | Empty 
            | ExprStatement Undefined -> false
            | DoNotReturn -> 
                go <- false
                false
            | Break _
            | Continue _
            | Throw _
            | Return _ ->
                if go then
                    go <- false
                    true
                else false
            | FuncDeclaration _ -> true
            | _ -> go
        )    
    match woEmpty with
    | [] -> Empty
    | [s] -> s
    | _ -> Block woEmpty

/// Combines a list of AST.Expressions into a single AST.Expression
let CombineExpressions exprs =
    let rec collect es =
        es |> Seq.collect (fun e ->  
            match IgnoreExprSourcePos e with 
            | Undefined -> Seq.empty 
            | Sequential i -> collect i
            | i -> Seq.singleton i
        )
    match collect exprs |> List.ofSeq with
    | [] -> Undefined
    | [ a ] -> a
    | res -> Sequential res

/// Creates a GlobalAccess case from an access list in normal order
let Global a = GlobalAccess (Address.LibAddr a)

/// Make a proxy for a by-address value, having two functions for get/set.
let MakeRef getVal setVal typ =
    let value = Id.New("v", false, ?typ = typ)
    Object [
        "get", MemberKind.Simple, (Function ([], None, typ, Return getVal))
        "set", MemberKind.Simple, (Function ([value], None, None, ExprStatement (setVal (Var value))))
    ]

/// Make a proxy for a out argument, having a setter function.
let MakeOutRef setVal typ =
    let value = Id.New("v", false)
    Object [
        "set", MemberKind.Simple, (Function ([value], None, typ, ExprStatement (setVal (Var value))))
    ]

/// Make a proxy for an in argument, having a getter function.
let MakeInRef getVal typ =
    Object [
        "get", MemberKind.Simple, (Function ([], None, typ, Return getVal))
    ]

/// Gets the value from a by-address value proxy
let GetRef r =
    Appl(ItemGet (r, Value (String "get"), Pure), [], NoSideEffect, Some 0)

/// Sets the value of a by-address value proxy
let SetRef r v =
    Appl(ItemGet (r, Value (String "set"), Pure), [v], NonPure, Some 1)

/// recognizes .NET names for binary operators
let (|BinaryOpName|_|) = function
    | "op_Addition" -> Some BinaryOperator.``+``
    | "op_Subtraction" -> Some BinaryOperator.``-``
    | "op_Multiply" -> Some BinaryOperator.``*``
    | "op_Division" -> Some BinaryOperator.``/``
    | "op_Exponentiation" -> Some BinaryOperator.``**``
    | "op_Modulus" -> Some BinaryOperator.``%``
    | "op_ExclusiveOr" -> Some BinaryOperator.``^``
    | "op_BitwiseAnd" -> Some BinaryOperator.``&``
    | "op_BitwiseOr" -> Some BinaryOperator.``|``
    | "op_LogicalAnd" -> Some BinaryOperator.``&&``
    | "op_LogicalOr" -> Some BinaryOperator.``||``
    | "op_LeftShift" -> Some BinaryOperator.``<<``
    | "op_RightShift" -> Some BinaryOperator.``>>``
    | "op_Equality" -> Some BinaryOperator.``==``
    | "op_Inequality" -> Some BinaryOperator.``!=``
    | "op_GreaterThan" -> Some BinaryOperator.``>``
    | "op_LessThan" -> Some BinaryOperator.``<``
    | "op_GreaterThanOrEqual" -> Some BinaryOperator.``>=``
    | "op_LessThanOrEqual" -> Some BinaryOperator.``<=``
    | _ -> None

/// recognizes .NET names for unary operators
let (|UnaryOpName|_|) = function
    | "op_UnaryPlus" -> Some UnaryOperator.``+``
    | "op_LogicalNot" -> Some UnaryOperator.``~``
    | "op_UnaryNegation" -> Some UnaryOperator.``-``
    | "op_OnesComplement" -> Some UnaryOperator.``~``
    | _ -> None

let erasedUnions = 
    System.Collections.Generic.HashSet (
        seq {
            yield TypeDefinition {
                Assembly = "WebSharper.Core"
                FullName = "WebSharper.JavaScript.Optional`1"
            }
            yield TypeDefinition {
                Assembly = "WebSharper.Core"
                FullName = "WebSharper.JavaScript.ItemOrArray`1"
            }
            for i in 2 .. 7 ->
                TypeDefinition {
                    Assembly = "WebSharper.Core"
                    FullName = "WebSharper.JavaScript.Union`" + string i
                }    
        }
    )

let smallIntegralTypeSizes =
    Map [
        "System.Byte", (0u, 255u)
        "System.SByte", (128u, 255u)
        "System.UInt16", (0u, 65535u)
        "System.Int16", (32768u, 65535u)
        "System.UInt32", (0u, 4294967295u)
        "System.Int32", (2147483648u, 4294967295u)
    ]

let smallIntegralTypes =
    smallIntegralTypeSizes
    |> Map.toSeq |> Seq.map fst |> Set

let bigIntegralTypes =
    Set [
        "System.Int64"
        "System.UInt64" 
        "System.Numerics.BigInteger"
    ]

let integralTypes =  smallIntegralTypes + bigIntegralTypes

let scalarTypes =
    integralTypes
    + Set [
        "System.Double"
        "System.Single"
        "System.TimeSpan"
        "System.DateTime"
    ]

let comparableTypes =
    scalarTypes
    + Set [
        "System.String"
        "System.Char"
    ]

type private NumericTypeKind =
    | SmallIntegralType of uint32 * uint32
    | BigIntegralType
    | ScalarType
    | DecimalType
    | CharType
    | StringType
    | NonNumericType        

let private getNumericTypeKind n =
    match smallIntegralTypeSizes |> Map.tryFind n with
    | Some range -> SmallIntegralType range
    | _ ->
    if bigIntegralTypes.Contains n then BigIntegralType
    elif scalarTypes.Contains n then ScalarType
    elif n = "System.Char" then CharType
    elif n = "System.String" then StringType
    elif n = "System.Decimal" then DecimalType
    else NonNumericType

let private floatCtor =
    Constructor { CtorParameters = [ NonGenericType Definitions.Float ] }

let private int64Ctor =
    Constructor {
        CtorParameters = [ NonGenericType (TypeDefinition { Assembly = "netstandard"; FullName = "System.Int64" }) ]
    }

let private parseDecimal =
    Method {
        MethodName = "Parse"
        Parameters = [ NonGenericType Definitions.String ]
        ReturnType = NonGenericType Definitions.Decimal
        Generics = 0      
    } |> NonGeneric

let private opModule =
    TypeDefinition {
        Assembly = "FSharp.Core"
        FullName = "Microsoft.FSharp.Core.Operators"
    } |> NonGeneric

let private toIntMeth =
    Method {
        MethodName = "toInt"
        Parameters = [ NonGenericType Definitions.Float ]
        ReturnType = NonGenericType Definitions.Int
        Generics = 0      
    } |> NonGeneric

let private toUIntMeth =
    Method {
        MethodName = "toUInt"
        Parameters = [ NonGenericType Definitions.Float ]
        ReturnType = NonGenericType Definitions.Int
        Generics = 0      
    } |> NonGeneric

let private parseIntegralMeth =
    Method {
        MethodName = "parseIntegral"
        Parameters = [ NonGenericType Definitions.String ]
        ReturnType = NonGenericType Definitions.Float
        Generics = 0      
    } |> NonGeneric

let private parseBigIntegralMeth =
    Method {
        MethodName = "parseBigIntegral"
        Parameters = [ NonGenericType Definitions.String ]
        ReturnType = NonGenericType (TypeDefinition { Assembly = "netstandard"; FullName = "System.Int64" })
        Generics = 0      
    } |> NonGeneric

let private parseFloatingMeth =
    Method {
        MethodName = "parseFloating"
        Parameters = [ NonGenericType Definitions.String ]
        ReturnType = NonGenericType Definitions.Float
        Generics = 0      
    } |> NonGeneric

/// Double.Parse: throws a FormatException if the string is not a number
let ParseFloating expr =
    Call(None, opModule, parseFloatingMeth, [expr])

let MathTrunc expr =
    Appl(ItemGet(Global ["Math"], Value (String "trunc"), Pure), [expr], Pure, Some 1)

let NumericConversion (fromTyp: TypeDefinition) (toTyp: TypeDefinition) expr =
    let toNumber expr =
        Appl(Global ["Number"], [expr], Pure, Some 1)
    let toDecimal expr =
        Ctor (NonGeneric Definitions.Decimal, floatCtor, [expr])
    let toBigInt expr =
        Appl(Global ["BigInt"], [expr], Pure, Some 1)
    let charCode expr =
        Appl(ItemGet(expr, Value (String "charCodeAt"), Pure), [ Value (Int 0) ], Pure, None)
    let fromCharCode expr =
        Appl(Global ["String"; "fromCharCode"], [expr], Pure, Some 1)
    let toString expr =
        Appl(Global ["String"], [expr], Pure, Some 1)
    let toIntegral (neg: uint32) (mask: uint32) expr =
        if mask = 4294967295u then
            if neg = 0u then
                Call(None, opModule, toUIntMeth, [expr])
            else
                Call(None, opModule, toIntMeth, [expr])
        elif neg = 0u then
            expr ^& !~(UInt32 mask)   
        else
            ((expr ^+ !~(UInt32 neg)) ^& !~(UInt32 mask)) ^- !~(UInt32 neg) 
    let toIntegralFromBigInt (neg: uint32) (mask: uint32) expr =
        if neg = 0u then
            toNumber (expr ^& !~(UInt64 (uint64 mask)))   
        else
            toNumber (((expr ^+ !~(UInt64 (uint64 neg))) ^& !~(UInt64 (uint64 mask))) ^- !~(UInt64 (uint64 neg))) 
    match getNumericTypeKind fromTyp.Value.FullName, getNumericTypeKind toTyp.Value.FullName with
    | SmallIntegralType _, ScalarType
    | BigIntegralType, BigIntegralType
    | ScalarType, ScalarType
    | DecimalType, DecimalType
    | CharType, (CharType | StringType)
    | StringType, StringType
        -> expr
    | SmallIntegralType _, BigIntegralType -> 
        toBigInt expr
    | BigIntegralType, ScalarType ->
        toNumber expr
    | ScalarType, SmallIntegralType (neg, mask) when neg <> 0u && mask <> 4294967295u
        // truncated first: adding neg to a negative fraction would round it down
        -> MathTrunc expr |> toIntegral neg mask
    | (SmallIntegralType _ | ScalarType), SmallIntegralType (neg, mask)
        -> expr |> toIntegral neg mask
    | BigIntegralType, SmallIntegralType (neg, mask)
        -> expr |> toIntegralFromBigInt neg mask
    | ScalarType, BigIntegralType
        -> toBigInt(Appl(Global ["Math"; "trunc"], [expr], Pure, Some 1))
    | (SmallIntegralType _ | ScalarType), CharType
        -> fromCharCode expr
    | (BigIntegralType | DecimalType), CharType
        -> fromCharCode (toNumber expr)
    | CharType, ScalarType
        -> charCode expr
    | CharType, BigIntegralType
        -> toBigInt (charCode expr)
    | CharType, SmallIntegralType (neg, mask) -> 
        if mask >= uint32 System.Int32.MaxValue then
            charCode expr
        else
            charCode expr |> toIntegral neg mask
    | CharType, DecimalType
        -> charCode expr |> toDecimal
    | (SmallIntegralType _ | BigIntegralType | ScalarType | DecimalType | NonNumericType), StringType
        -> toString expr
    | StringType, ScalarType
        -> ParseFloating expr
    | (DecimalType | NonNumericType), ScalarType
        -> toNumber expr
    | StringType, BigIntegralType
        -> Call(None, opModule, parseBigIntegralMeth, [expr])
    | NonNumericType, BigIntegralType
        -> toBigInt expr
    | DecimalType, BigIntegralType
        -> toBigInt (toString (Appl(ItemGet(expr, Value (String "trunc"), Pure), [], Pure, Some 0)))
    | StringType, SmallIntegralType (neg, mask)
        -> Call(None, opModule, parseIntegralMeth, [expr]) |> toIntegral neg mask
    | (DecimalType | NonNumericType), SmallIntegralType (neg, mask)
        -> MathTrunc (toNumber expr) |> toIntegral neg mask
    | (SmallIntegralType _ | ScalarType), DecimalType
        -> toDecimal expr
    | BigIntegralType, DecimalType
        -> Ctor (NonGeneric Definitions.Decimal, int64Ctor, [expr])
    | StringType, DecimalType
        -> Call(None, NonGeneric toTyp, parseDecimal, [expr])
    | _ ->
        expr

/// Change every occurence of one Id to another
type ReplaceId(fromId, toId) =
    inherit Transformer()
    
    override this.TransformId i =
        if i = fromId then toId else i

/// Change every occurence of multiple Ids
type ReplaceIds(repl : System.Collections.Generic.IDictionary<Id, Id>) =
    inherit Transformer()
    
    override this.TransformId i =
        match repl.TryGetValue i with
        | true, j -> j
        | _ -> i

let EmbedAST<'T> (v: Expression) : FSharp.Quotations.Expr<'T> =
    FSharp.Quotations.Expr.Value(v, typeof<'T>) 
    |> FSharp.Quotations.Expr.Cast

module TSType =
    open System

    let Basic x = TSType.Named [ x ]
    let (|Basic|_|) = function
        | TSType.Named [ x ] -> Some x
        | _ -> None
    let OfVar x = TSType.Imported (x, [])
    let (|OfVar|_|) = function
        | TSType.Imported (x, []) -> Some x
        | _ -> None
    let Object = Basic "object"
    let (|Object|_|) = function
        | Basic "object" -> Some ()
        | _ -> None
    let Null = Basic "null"
    let (|Null|_|) = function
        | Basic "null" -> Some ()
        | _ -> None
    let String = Basic "string"
    let (|String|_|) = function
        | Basic "string" -> Some ()
        | _ -> None
    let Number = Basic "number"
    let (|Number|_|) = function
        | Basic "number" -> Some ()
        | _ -> None
    let Boolean = Basic "boolean"
    let (|Boolean|_|) = function
        | Basic "boolean" -> Some ()
        | _ -> None
    let Never = Basic "never"
    let (|Never|_|) = function
        | Basic "never" -> Some ()
        | _ -> None
    let Void = Basic "void"
    let (|Void|_|) = function
        | Basic "void" -> Some ()
        | _ -> None
    let private Array = Basic "Array"
    let ArrayOf t = TSType.Generic(Array, [ t ])
    let (|ArrayOf|_|) t = 
        match t with
        | TSType.Generic(TSType.Named [ "Array" ], [ t ]) -> Some t
        | _ -> None
    let LambdaWithOpt (a, r) = TSType.Function(None, a, None, r)
    /// A function type with required parameters. A parameter of generic type is required too: a lambda typed
    /// `(a: T) => R` can be passed where an F# function is expected under strictFunctionTypes, and when `T` is
    /// `void`, TypeScript allows calling the function without an argument.
    let Lambda (a, r) = 
        TSType.Function(None, a |> List.map (fun a -> a, false), None, r)

    /// Error in a TypeScript type annotation, with the position in the text
    exception TypeParseError of Position: int * Reason: string * TypeText: string with
        override this.Message =
            sprintf "Cannot parse TypeScript type at position %d: %s, in: %s" this.Position this.Reason this.TypeText

    /// Recursive-descent parser for the TypeScript type subset WebSharper uses in `[<Type>]`
    /// attributes and in inline JavaScript annotations:
    /// primitives, named and generic types, arrays, tuples, unions, intersections, function and
    /// constructor types, object literal types, string and number literal types, plus
    /// `$0`, `$1`.. for the generic parameters of the member or type,
    /// `$wstype(Assembly/Full.TypeName)` for a type translated by WebSharper and
    /// `$import(Name, module)` for an export of a JavaScript module,
    /// `$wsruntime.Name` for a type exported by the WebSharper runtime.
    type private TypeParser(text: string, generic: string -> option<int>) =
        let mutable pos = 0

        let fail msg = raise (TypeParseError (pos, msg, text))

        let skipWs () =
            while pos < text.Length && Char.IsWhiteSpace text.[pos] do pos <- pos + 1

        let isIdStart c = Char.IsLetter c || c = '_' || c = '$'
        let isIdPart c = Char.IsLetterOrDigit c || c = '_' || c = '$'

        let peekChar () =
            skipWs ()
            if pos < text.Length then text.[pos] else '\000'

        let startsWith (s: string) =
            skipWs ()
            System.String.CompareOrdinal(text, pos, s, 0, s.Length) = 0

        let tryEat (s: string) =
            if startsWith s then pos <- pos + s.Length; true else false

        let eat (s: string) =
            if not (tryEat s) then fail (sprintf "expecting '%s'" s)

        let ident () =
            skipWs ()
            let start = pos
            if pos < text.Length && isIdStart text.[pos] then
                pos <- pos + 1
                while pos < text.Length && isIdPart text.[pos] do pos <- pos + 1
                text.Substring(start, pos - start)
            else fail "expecting an identifier"

        let isIdNext () =
            let c = peekChar ()
            isIdStart c

        /// Raw text up to the matching closing parenthesis, for `$wstype(...)` and `$import(...)`
        let rawArgument () =
            let start = pos
            let mutable depth = 1
            while depth > 0 do
                if pos >= text.Length then fail "expecting ')'"
                match text.[pos] with
                | '(' -> depth <- depth + 1
                | ')' -> depth <- depth - 1
                | _ -> ()
                pos <- pos + 1
            text.Substring(start, pos - 1 - start).Trim()

        member this.Parse() =
            let t = this.Type()
            skipWs ()
            if pos < text.Length then fail "unexpected text after the type"
            t

        /// A full type, with a function type allowed as the result of a function type
        member this.Type() : TSType =
            let start = pos
            if peekChar () = '(' then
                match this.TryFunction() with
                | Some f -> f
                | None ->
                    pos <- start
                    this.Union()
            elif startsWith "new" && (pos + 3 >= text.Length || not (isIdPart text.[pos + 3])) then
                pos <- pos + 3
                eat "("
                let ps = this.Parameters()
                eat "=>"
                let r = this.Type()
                TSType.New(ps |> List.map (fun (_, t, _, _) -> t), r)
            else this.Union()

        /// `(a: T, b?: U, ...c: V[]) => R`, None if the text is not a function type
        member this.TryFunction() =
            try
                eat "("
                let ps = this.Parameters()
                if tryEat "=>" then
                    let r = this.Type()
                    let thisPar = ps |> List.tryPick (fun (n, t, _, _) -> if n = "this" then Some t else None)
                    let ps = ps |> List.filter (fun (n, _, _, _) -> n <> "this")
                    let args = ps |> List.filter (fun (_, _, _, rest) -> not rest) |> List.map (fun (_, t, o, _) -> t, o)
                    let rest =
                        ps |> List.tryPick (fun (_, t, _, rest) ->
                            if rest then Some (match t with ArrayOf e -> e | _ -> t) else None
                        )
                    Some (TSType.Function(thisPar, args, rest, r))
                else None
            with TypeParseError _ -> None

        /// Parameter list after `(`, up to and including `)`: name, type, optional, rest
        member this.Parameters() =
            let rec loop acc =
                if tryEat ")" then List.rev acc else
                let rest = tryEat "..."
                let n = ident ()
                let opt = tryEat "?"
                let t = if tryEat ":" then this.Type() else TSType.Any
                let acc = (n, t, opt, rest) :: acc
                if tryEat "," then loop acc
                else eat ")"; List.rev acc
            loop []

        member this.Union() =
            tryEat "|" |> ignore
            let first = this.Intersection()
            let rec loop acc =
                if startsWith "|" && not (startsWith "||") then
                    pos <- pos + 1
                    loop (this.Intersection() :: acc)
                else List.rev acc
            match loop [ first ] with
            | [ t ] -> t
            | ts -> TSType.Union ts

        member this.Intersection() =
            tryEat "&" |> ignore
            let first = this.Postfix()
            let rec loop acc =
                if startsWith "&" && not (startsWith "&&") then
                    pos <- pos + 1
                    loop (this.Postfix() :: acc)
                else List.rev acc
            match loop [ first ] with
            | [ t ] -> t
            | ts -> TSType.Intersection ts

        /// A primary type with `[]` array suffixes
        member this.Postfix() =
            let mutable t = this.Primary()
            let isArraySuffix () =
                startsWith "[" &&
                    let mutable q = pos + 1
                    while q < text.Length && Char.IsWhiteSpace text.[q] do q <- q + 1
                    q < text.Length && text.[q] = ']'
            while isArraySuffix () do
                eat "["
                eat "]"
                t <- ArrayOf t
            t

        member this.TypeArguments() =
            let rec loop acc =
                let acc = this.Type() :: acc
                if tryEat "," then loop acc
                else eat ">"; List.rev acc
            loop []

        member this.Primary() : TSType =
            match peekChar () with
            | '(' ->
                eat "("
                let t = this.Type()
                eat ")"
                t
            | '[' ->
                eat "["
                if tryEat "]" then TSType.Tuple [] else
                let rec loop acc =
                    let acc = this.Type() :: acc
                    if tryEat "," then loop acc
                    else eat "]"; List.rev acc
                TSType.Tuple (loop [])
            | '{' ->
                eat "{"
                this.TypeLiteral()
            | ('"' | '\'') as q ->
                let start = pos
                pos <- pos + 1
                while pos < text.Length && text.[pos] <> q do
                    if text.[pos] = '\\' then pos <- pos + 1
                    pos <- pos + 1
                if pos >= text.Length then fail "unterminated string literal type"
                pos <- pos + 1
                TSType.Named [ text.Substring(start, pos - start) ]
            | c when Char.IsDigit c || c = '-' ->
                let start = pos
                pos <- pos + 1
                while pos < text.Length && (Char.IsLetterOrDigit text.[pos] || text.[pos] = '.') do pos <- pos + 1
                TSType.Named [ text.Substring(start, pos - start) ]
            | c when isIdStart c ->
                // `$wstype(...)` and `$import(...)` arguments are raw text or string literals
                // (inline JavaScript can only contain the latter)
                let unquote (s: string) =
                    let s = s.Trim()
                    if s.Length >= 2 && (s.[0] = '"' || s.[0] = '\'') && s.[s.Length - 1] = s.[0] then
                        s.Substring(1, s.Length - 2)
                    else s
                let isSpecial name =
                    startsWith name &&
                        let mutable q = pos + name.Length
                        while q < text.Length && Char.IsWhiteSpace text.[q] do q <- q + 1
                        q < text.Length && text.[q] = '('
                if isSpecial "$wstype" then
                    pos <- pos + 7
                    eat "("
                    let path = rawArgument () |> unquote
                    let path = if path.StartsWith "../" then path.Substring 3 else path
                    let typ =
                        match path.IndexOf '/' with
                        | -1 -> fail "expecting $wstype(Assembly/TypeName)"
                        | i -> TSType.Importing (Address.TypeDefaultExport { Assembly = path.Substring(0, i); TypeName = path.Substring(i + 1) })
                    if tryEat "<" then
                        TSType.Generic(typ, this.TypeArguments())
                    else
                        // a generic type without arguments gets the generic parameters of the annotated type
                        match path.LastIndexOf '`' with
                        | -1 -> typ
                        | i ->
                            match Int32.TryParse(path.Substring(i + 1)) with
                            | true, n when n > 0 -> TSType.Generic(typ, List.init n TSType.Param)
                            | _ -> typ
                elif startsWith "$wsruntime." then
                    // a type exported by the WebSharper runtime, e.g. `$wsruntime.Delegate`
                    pos <- pos + 11
                    let typ = TSType.Importing (Address.Runtime (ident ()))
                    if tryEat "<" then
                        TSType.Generic(typ, this.TypeArguments())
                    else typ
                elif isSpecial "$import" then
                    pos <- pos + 7
                    eat "("
                    let arg = rawArgument ()
                    match arg.Split(',') |> Seq.map unquote |> List.ofSeq with
                    | [ m ] -> TSType.Importing (Address.Import "" (None, m))
                    | [ n; m ] -> TSType.Importing (Address.Import "" (Some n, m))
                    | _ -> fail "expecting $import(Name, module) or $import(module)"
                else
                let start = pos
                let n = ident ()
                if n.Length > 1 && n.[0] = '$' && Seq.forall Char.IsDigit (n.Substring 1) then
                    TSType.Param (int (n.Substring 1))
                else
                match n with
                | "any" -> TSType.Any
                | "typeof" | "keyof" | "infer" | "readonly" | "unique" | "asserts" | "is" ->
                    pos <- start
                    fail (sprintf "'%s' types are not supported" n)
                | _ ->
                let rec dotted acc =
                    if peekChar () = '.' && not (startsWith "...") then
                        pos <- pos + 1
                        dotted (ident () :: acc)
                    else List.rev acc
                let names = dotted [ n ]
                let named =
                    match names with
                    | [ g ] ->
                        match generic g with
                        | Some i -> TSType.Param i
                        | None -> TSType.Named names
                    | _ -> TSType.Named names
                if startsWith "<" then
                    pos <- pos + 1
                    TSType.Generic(named, this.TypeArguments())
                else named
            | '\000' -> fail "unexpected end of type"
            | c -> fail (sprintf "unexpected '%c'" c)

        /// Members of an object literal type after `{`, up to and including `}`
        member this.TypeLiteral() =
            let rec loop acc =
                if tryEat "}" then List.rev acc else
                if startsWith "[" then
                    // index signature: { [key: string]: T }
                    eat "["
                    ident () |> ignore
                    eat ":"
                    this.Type() |> ignore
                    eat "]"
                    eat ":"
                    let t = this.Type()
                    (tryEat "," || tryEat ";") |> ignore
                    eat "}"
                    if not (List.isEmpty acc) then fail "an index signature can only be the only member"
                    [ "[]", MemberKind.Simple, t ]
                else
                let n =
                    match peekChar () with
                    | ('"' | '\'') as q ->
                        pos <- pos + 1
                        let start = pos
                        while pos < text.Length && text.[pos] <> q do pos <- pos + 1
                        let s = text.Substring(start, pos - start)
                        pos <- pos + 1
                        s
                    | _ -> ident ()
                let opt = tryEat "?"
                let mem =
                    if peekChar () = '(' then
                        eat "("
                        let ps = this.Parameters()
                        eat ":"
                        let r = this.Type()
                        TSType.Function(None, ps |> List.map (fun (_, t, o, _) -> t, o), None, r)
                    else
                        eat ":"
                        this.Type()
                let acc = ((if opt then n + "?" else n), MemberKind.Simple, mem) :: acc
                if tryEat "," || tryEat ";" then loop acc
                else eat "}"; List.rev acc
            match loop [] with
            | [ "[]", _, t ] -> TSType.ObjectOf t
            | mems -> TSType.TypeLiteral mems

    /// Parses a TypeScript type, resolving single identifiers with `generic` to generic parameters.
    /// Raises TypeParseError for unsupported or invalid syntax.
    let ParseWith (generic: string -> option<int>) (text: string) =
        TypeParser(text, generic).Parse()

    /// Parses the TypeScript type of a `[<Type>]` attribute. Text outside the supported subset
    /// is kept as is, written to the output unchanged.
    let Parse (x: string) =
        try ParseWith (fun _ -> None) x
        with TypeParseError _ ->
            TSType.Named (List.ofArray (x.Split('.')))
