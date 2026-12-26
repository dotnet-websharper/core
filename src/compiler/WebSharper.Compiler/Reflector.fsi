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

// Uses reflection to get inline and macro information.
// Used by WebSharper Interface Generator
module WebSharper.Compiler.Reflector

open WebSharper.Core.AST

/// The attributes of a field with their constructor arguments, None if the assembly has no such field.
val FieldAttributes : assembly: WebSharper.Compiler.PEMetadata.PEAssembly -> typ: TypeDefinition -> field: string -> option<list<TypeDefinition * WebSharper.Core.Metadata.ParameterObject[]>>

val TransformAssembly : prototypes: IDictionary<string, string> -> hasTypes: bool -> WebSharper.Compiler.PEMetadata.PEAssembly -> WebSharper.Core.Metadata.Info