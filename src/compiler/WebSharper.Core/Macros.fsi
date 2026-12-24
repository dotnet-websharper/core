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

/// Defines macros used by proxy definitions.
module WebSharper.Core.Macros

open WebSharper.Core

[<Sealed>]
type Arith =
    inherit Macro
    new : unit -> Arith

[<Sealed>]
type NumericMacro =
    inherit Macro
    new : unit -> NumericMacro

[<Sealed>]
type DivideByIntMacro =
    inherit Macro
    new : unit -> DivideByIntMacro

[<Sealed>]
type SumOrAverageMacro =
    inherit Macro
    new : unit -> SumOrAverageMacro

[<Sealed>]
type Char =
    new : unit -> Char
    inherit Macro

[<Sealed>]
type Range =
    new : unit -> Range
    inherit Macro

[<Sealed>]
type Step =
    new : unit -> Step
    inherit Macro

[<Sealed>]
type Conversion =
    new : unit -> Conversion
    inherit Macro

[<Sealed>]
type Op =
    new : unit -> Op
    inherit Macro

[<Sealed>]
type Abs =
    new : unit -> Abs
    inherit Macro

/// The `pown` operator.
[<Sealed>]
type PowInteger =
    new : unit -> PowInteger
    inherit Macro

/// F# Checked.(+), (-), (*), (~-): throw OverflowException outside the type's range
[<Sealed>]
type CheckedArith =
    new : unit -> CheckedArith
    inherit Macro

/// F# Checked conversions (Checked.int, ...): throw OverflowException outside the target type's range
[<Sealed>]
type CheckedConversion =
    new : unit -> CheckedConversion
    inherit Macro

/// `max`/`min` on floats: NaN when either argument is NaN, as in .NET.
[<Sealed>]
type FloatMinMax =
    new : unit -> FloatMinMax
    inherit Macro

[<Sealed>]
type Sign =
    new : unit -> Sign
    inherit Macro

[<Sealed>]
type String =
    new : unit -> String
    inherit Macro

[<Sealed>]
type New =
    new : unit -> New
    inherit Macro

[<Sealed>]
type FuncWithArgs =
    new : unit -> FuncWithArgs
    inherit Macro

[<Sealed>]
type FuncWithArgsRest =
    new : unit -> FuncWithArgsRest
    inherit Macro

[<Sealed>]
type FuncWithThis =
    new : unit -> FuncWithThis
    inherit Macro

[<Sealed>]
type JSThisCall =
    new : unit -> JSThisCall
    inherit Macro

[<Sealed>]
type JSParamsCall =
    new : unit -> JSParamsCall
    inherit Macro

[<Sealed>]
type JSThisParamsCall =
    new : unit -> JSThisParamsCall
    inherit Macro

[<Sealed>]
type GetJS =
    new : unit -> GetJS
    inherit Macro

[<Sealed>]
type PrintF =
    new : unit -> PrintF
    inherit Macro

[<AbstractClass>]
type StringInterpolationBase =
    new : unit -> StringInterpolationBase
    inherit Macro

    abstract Process: stringParts: list<string> * holes: list<WebSharper.Core.AST.Expression> -> MacroResult

[<Sealed>]
type JSVerbatim =
    new : unit -> JSVerbatim
    inherit StringInterpolationBase

[<Sealed>]
type JSHtml =
    new : unit -> JSHtml
    inherit StringInterpolationBase

[<Sealed>]
type Comp =
    inherit Macro
    new : unit -> Comp

[<Sealed>]
type EqualityComparer =
    new : unit -> EqualityComparer
    static member GetDefault : Metadata.ICompilation * AST.Type -> MacroResult
    inherit Macro

[<Sealed>]
type Comparer =
    new : unit -> Comparer
    static member GetDefault : Metadata.ICompilation * AST.Type -> MacroResult
    inherit Macro

[<Sealed>]
type DefaultOf =
    new : unit -> DefaultOf
    inherit Macro

/// The same as DefaultOf, but null for a type parameter that is not resolved by inlining, instead of an error
[<Sealed>]
type DefaultOrNull =
    new : unit -> DefaultOrNull
    inherit Macro

[<Sealed>]
type DefaultToUndefined =
    new : unit -> DefaultToUndefined
    inherit Macro

[<Sealed>]
type TypeTest =
    new : unit -> TypeTest
    inherit Macro

[<Sealed>]
type Unbox =
    new : unit -> Unbox
    inherit Macro

[<Sealed>]
type InlineJS =
    new : unit -> InlineJS
    inherit Macro

[<Sealed>]
type ImportJS =
    new : unit -> ImportJS
    inherit Macro

[<Sealed>]
type StringFormat =
    new : unit -> StringFormat
    inherit Macro

[<Sealed>]
type Tuple =
    new : unit -> Tuple
    inherit Macro

[<Sealed>]
type TupleExtensions =
    new : unit -> TupleExtensions
    inherit Macro

[<Sealed>]
type WebWorker =
    new : unit -> WebWorker
    inherit Macro

/// Cuts the result of integer arithmetic to the size of the type (by its full name), as .NET's unchecked
/// arithmetic wraps around; 32-bit multiplication uses Math.imul
val wrapIntegral : fullName: string -> AST.Expression -> AST.Expression

val UncheckedEquals : AST.Expression -> AST.Expression -> AST.Expression

/// Generic comparison of two values, the result is -1, 0 or 1
val UncheckedCompare : AST.Expression -> AST.Expression -> AST.Expression

/// Converts a value to string like String.Format and interpolated strings do (WebSharper.Formatting.FormatValue):
/// null is "", booleans are "True"/"False", numbers use .NET's format and the given format string
val formatValue : AST.Expression -> string -> AST.Expression

/// Formats a number with a .NET numeric format string expression (WebSharper.Formatting.FormatNumber)
val formatNumber : AST.Expression -> AST.Expression -> AST.Expression
