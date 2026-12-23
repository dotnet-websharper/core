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

/// TypeScript types in `[<Type>]` attributes and in inline JavaScript
module WebSharper.Core.JavaScript.Test.TypeScriptTests

open NUnit.Framework
open WebSharper.Core.AST

let private named n = TSType.Named [ n ]
let private num = named "number"
let private str = named "string"
let private wstype asm name = TSType.Importing (Address.TypeDefaultExport { Assembly = asm; TypeName = name })

let private parse s = TSType.ParseWith (fun _ -> None) s

let private parseFails s =
    try
        parse s |> ignore
        false
    with TSType.TypeParseError _ -> true

module P = WebSharper.Core.JavaScript.Parser
module S = WebSharper.Core.JavaScript.Syntax
type private B = S.BinaryOperator

let rec private noPos (e: S.Expression) =
    match e with
    | S.ExprPos (e, _) -> noPos e
    | S.Cast (t, e) -> S.Cast (noPos t, noPos e)
    | S.Binary (a, o, b) -> S.Binary (noPos a, o, noPos b)
    | S.Conditional (a, b, c) -> S.Conditional (noPos a, noPos b, noPos c)
    | e -> e

let private jsExpr s = P.ParseExpression (P.Source.FromString s) |> noPos

let private jsFails s =
    try
        jsExpr s |> ignore
        false
    with P.ParserError _ -> true

let private jsStmt s =
    match P.ParseProgram (P.Source.FromString s) with
    | [ s ] -> S.IgnoreStatementPos s
    | _ -> failwith "Not a single statement."

let private jsVar n = S.Var (S.Id.New n)
let private typeText t = S.Var (S.Id.New (t, typn = true))

let private parseG s =
    TSType.ParseWith (function "T" -> Some 0 | "U" -> Some 1 | _ -> None) s

[<Test>]
let Run () =

    Section "TypeScript types"

    Test "primitives and names" {
        parse "number" =? num
        parse " string " =? str
        parse "any" =? TSType.Any
        parse "Dom.Element" =? TSType.Named [ "Dom"; "Element" ]
        parse "'a'" =? named "'a'"
        parse "\"a.b\"" =? named "\"a.b\""
        parse "-1" =? named "-1"
    }

    Test "generics and arrays" {
        parse "Promise<void>" =? TSType.Generic (named "Promise", [ named "void" ])
        parse "Map<string, Array<number>>" =? TSType.Generic (named "Map", [ str; TSType.Generic (named "Array", [ num ]) ])
        parse "number[]" =? TSType.ArrayOf num
        parse "number[][]" =? TSType.ArrayOf (TSType.ArrayOf num)
        parse "(number | string)[]" =? TSType.ArrayOf (TSType.Union [ num; str ])
        parse "[number, string]" =? TSType.Tuple [ num; str ]
        parse "[]" =? TSType.Tuple []
    }

    Test "unions and intersections" {
        parse "number | string" =? TSType.Union [ num; str ]
        parse "| number | string" =? TSType.Union [ num; str ]
        parse "A & B | C" =? TSType.Union [ TSType.Intersection [ named "A"; named "B" ]; named "C" ]
    }

    Test "function types" {
        parse "() => void" =? TSType.Function (None, [], None, named "void")
        parse "(a: number, b?: string) => boolean" =? TSType.Function (None, [ num, false; str, true ], None, named "boolean")
        parse "(this: A, ...r: number[]) => void" =? TSType.Function (Some (named "A"), [], Some num, named "void")
        parse "(a: number) => (b: number) => number" =?
            TSType.Function (None, [ num, false ], None, TSType.Function (None, [ num, false ], None, num))
        parse "new (a: number) => A" =? TSType.New ([ num ], named "A")
        parse "(() => void)[]" =? TSType.ArrayOf (TSType.Function (None, [], None, named "void"))
    }

    Test "object literal types" {
        parse "{ a: number; b?: string }" =? TSType.TypeLiteral [ "a", MemberKind.Simple, num; "b?", MemberKind.Simple, str ]
        parse "{K: $0, V: $1}" =? TSType.TypeLiteral [ "K", MemberKind.Simple, TSType.Param 0; "V", MemberKind.Simple, TSType.Param 1 ]
        parse "{ f(x: number): string }" =? TSType.TypeLiteral [ "f", MemberKind.Simple, TSType.Function (None, [ num, false ], None, str) ]
        parse "{ [key: string]: number }" =? TSType.ObjectOf num
        parse "{}" =? TSType.TypeLiteral []
    }

    Test "generic parameters" {
        parse "$0" =? TSType.Param 0
        parse "$1[]" =? TSType.ArrayOf (TSType.Param 1)
        parseG "T" =? TSType.Param 0
        parseG "Map<T, U>" =? TSType.Generic (named "Map", [ TSType.Param 0; TSType.Param 1 ])
        parseG "T.X" =? TSType.Named [ "T"; "X" ]
        parse "T" =? named "T"
    }

    Test "WebSharper types and imports" {
        parse "$wstype(../WebSharper.StdLib/WebSharper.LazyExtensionsProxy.LazyRecord`1)<$0>" =?
            TSType.Generic (wstype "WebSharper.StdLib" "WebSharper.LazyExtensionsProxy.LazyRecord`1", [ TSType.Param 0 ])
        parse "$wstype(WebSharper.StdLib/System.Collections.Generic.IEnumerable`1)" =?
            TSType.Generic (wstype "WebSharper.StdLib" "System.Collections.Generic.IEnumerable`1", [ TSType.Param 0 ])
        parse "$wstype(A/B)" =? wstype "A" "B"
        parse "$import(BigNumber, mathjs)" =? TSType.Importing (Address.Import "" (Some "BigNumber", "mathjs"))
        parse "(a: $wstype(../WebSharper.StdLib/WebSharper.Concurrency.AsyncBody`1)<$0>) => void" =?
            TSType.Function (None, [ TSType.Generic (wstype "WebSharper.StdLib" "WebSharper.Concurrency.AsyncBody`1", [ TSType.Param 0 ]), false ], None, named "void")
    }

    Test "errors" {
        parseFails "number |" =? true
        parseFails "Array<number" =? true
        parseFails "keyof A" =? true
        parseFails "number string" =? true
    }

    Test "attribute text outside the subset is kept" {
        TSType.Parse "keyof A" =? TSType.Named [ "keyof A" ]
        TSType.Parse "number" =? num
    }

    Section "TypeScript in inline JavaScript"

    Test "as casts" {
        jsExpr "$0 as number" =? S.Cast (typeText "number", S.Var (S.Id.New "$0"))
        // `as` binds tighter than equality, looser than addition
        jsExpr "a + b as number" =? S.Cast (typeText "number", S.Binary (jsVar "a", B.``+``, jsVar "b"))
        jsExpr "a === b as number" =? S.Binary (jsVar "a", B.``===``, S.Cast (typeText "number", jsVar "b"))
        jsExpr "a as any as T" =? S.Cast (typeText "T", S.Cast (typeText "any", jsVar "a"))
        jsExpr "(a as Map<string, Array<number>>).size" =?
            S.Binary (S.Cast (typeText "Map < string , Array < number >>", jsVar "a"), B.``.``, S.Constant (S.String "size"))
        jsExpr "a as (x: number) => void" =? S.Cast (typeText "( x : number ) => void", jsVar "a")
        jsExpr "a as number[] | null" =? S.Cast (typeText "number [ ] | null", jsVar "a")
        jsExpr "a as number ? 1 : 2" =? S.Conditional (S.Cast (typeText "number", jsVar "a"), S.Constant (S.Number "1"), S.Constant (S.Number "2"))
        jsExpr "$x as $wstype(\"A/B`1\")<number>" =? S.Cast (typeText "$wstype ( \"A/B`1\" ) < number >", jsVar "$x")
        TSType.ParseWith (fun _ -> None) "$wstype ( \"A/B`1\" ) < number >" =? TSType.Generic (wstype "A" "B`1", [ num ])
        // a type at the end of the template
        jsExpr "a as Array<number>" =? S.Cast (typeText "Array < number >", jsVar "a")
        // `as` is still a usable name
        jsExpr "as + 1" =? S.Binary (jsVar "as", B.``+``, S.Constant (S.Number "1"))
    }

    Test "arrow function parameter annotations" {
        match jsExpr "(x: number, y?: string, ...r: T[]) => x" with
        | S.Lambda (None, [ x; y; r ], _, true, _) ->
            x.Type =? Some (typeText "number")
            (y.Optional, y.Type) =? (true, Some (typeText "string"))
            (r.Rest, r.Type) =? (true, Some (typeText "T [ ]"))
        | e -> failwithf "Unexpected: %A" e
    }

    Test "arrow function parameter with function type and default" {
        match jsExpr "(f: (a: number) => void = g) => f" with
        | S.Lambda (None, [ f ], _, true, _) ->
            f.Type =? Some (typeText "( a : number ) => void")
            f.DefaultValue.IsSome =? true
        | e -> failwithf "Unexpected: %A" e
    }

    Test "parenthesized expressions" {
        // a conditional is not mistaken for an optional parameter
        jsExpr "(a ? b : c)" =? S.Conditional (jsVar "a", jsVar "b", jsVar "c")
        jsFails "(x: number)" =? true
    }

    Test "function parameter and variable annotations" {
        match jsStmt "function f(x: number, y?: string) { var z: number = x; }" with
        | S.Function (_, [ x; y ], Some [ S.IgnoreSPos (S.Vars ([ z, Some _ ], _)) ], _) ->
            x.Type =? Some (typeText "number")
            (y.Optional, y.Type) =? (true, Some (typeText "string"))
            z.Type =? Some (typeText "number")
        | s -> failwithf "Unexpected: %A" s
    }

    Report ()
