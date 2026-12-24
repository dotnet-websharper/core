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

/// Defines custom attributes used by WebSharper projects.
namespace WebSharper

open System
type private A = Attribute
type private T = AttributeTargets
type private U = AttributeUsageAttribute

/// Marks union cases or properties that should be compiled to constants.
[<Sealed; U(T.Method|||T.Property)>]
type ConstantAttribute private () =
    inherit A()

    /// Constructs a boolean constant annotation.
    new (value: bool) = ConstantAttribute()

    /// Constructs an integer constant annotation.
    new (value: int) = ConstantAttribute()

    /// Constructs a floating constant annotation.
    new (value: float) = ConstantAttribute()

    /// Constructs a string or a null constant annotation.
    new (value: string) = ConstantAttribute()

/// Marks methods and constructors for inline compilation to JavaScript.
/// Inline members work by expanding JavaScript code templates
/// with placeholders of the form such as $0, $x, $this or $value
/// directly at the place of invocation. See also DirectAttribute.
/// If `assertReturnType = true` then creates a type assertion for the result type.
[<Sealed; U(T.Constructor|||T.Method|||T.Property)>]
type InlineAttribute(template: string, assertReturnType: bool) =
    inherit A()

    /// Comma separated list of variable names starting with a dollar
    /// that are expected to be found in the inline JavaScript.
    /// Any variable name starting with a dollar that is neither
    /// in this list nor an argument raises a warning.
    member val UsingDollarVariables : string = null with get, set

    member this.Template = template

    new () = InlineAttribute(null, false)

    new (template: string) = InlineAttribute(template, false)

/// Marks methods and constructors for direct compilation to a JavaScript function.
/// Direct members work by expanding JavaScript code templates
/// with placeholders of the form such as $0, $x, $this or $value
/// into the body of a JavaScript function. See also InlineAttribute.
[<Sealed; U(T.Constructor|||T.Method|||T.Property)>]
type DirectAttribute(template: string) =
    inherit A()

    /// Comma separated list of variable names starting with a dollar
    /// that are expected to be found in the inline JavaScript.
    /// Any variable name starting with a dollar that is neither
    /// in this list nor an argument raises a warning.
    member val UsingDollarVariables : string = null with get, set

/// Marks methods and constructors as pure, so the call may be erased by optimizer
/// or applied in different execution order. 
/// Do not use it on a member that reads state that can change, such as a mutable field
/// or the items of an array: a call could then return a value assigned after it.
[<Sealed; U(T.Constructor|||T.Method|||T.Property)>]
type PureAttribute() =
    inherit A()

/// Adds a compiler warning whenever annotated member is used from client-side code.
[<Sealed; U(T.Constructor|||T.Method|||T.Property)>]
type WarnAttribute(warning: string) =
    inherit A()

/// Special compilation options for the JavaScript translation.
type JavaScriptOptions =
    | None = 0x00000000
    /// Erases generic parameters inside this expression during WebSharper translation.
    /// You can get use this to translate `defaultof` inside a generic function.
    | DefaultToUndefined = 0x00000001
    /// Skips calling default interface implementations but calls into the method on 
    /// the object by name.
    | NoDefaultInterfaceImplementation = 0x00000010
    /// Enables client-server code sharing using auto-quoted event handlers.
    | SharedEventHandlers = 0x00000100

/// Marks methods, properties and constructors for compilation to JavaScript.
[<Sealed; U(T.Assembly|||T.Class|||T.Interface|||T.Module|||T.Constructor|||T.Method|||T.Property|||T.Event|||T.Struct|||T.Parameter|||T.Field, AllowMultiple = true)>]
type JavaScriptAttribute() =
    inherit A()

    /// Use JavaScript(false) to exclude a type or member from JavaScript compilation scope.
    new (enabled: bool) = JavaScriptAttribute()
    
    /// Specify a type full name or file name (without path) to include in JavaScript compilation.
    /// Use on assembly level.
    new (typeOrFile : string) = JavaScriptAttribute()

    /// Specify a type to include in JavaScript compilation.
    /// Use on assembly level.
    new (clientType : Type) = JavaScriptAttribute()

    /// Specify special compilation options.
    /// Scope is a single method only.
    new (options: JavaScriptOptions) = JavaScriptAttribute()

/// Annotates methods an constructors with custom compilation rules.
/// The supplied type should implement Macros.IMacro and a default constructor.
[<Sealed; U(T.Class|||T.Interface|||T.Constructor|||T.Method|||T.Property|||T.Event|||T.Struct, AllowMultiple = true)>]
type MacroAttribute private () =
    inherit A()

    new (macroType: Type) = MacroAttribute()
    new (macroType: Type, parameter: obj) = MacroAttribute()
    new (assemblyQualifiedName: string) = MacroAttribute() 
    new (assemblyQualifiedName: string, parameter: obj) = MacroAttribute() 

/// Annotates methods with a generator type that provides the method body.
/// The supplied type should implement Macros.IGenerator and a default constructor.
[<Sealed; U(T.Constructor|||T.Method|||T.Property|||T.Struct|||T.Class|||T.Interface)>]
type GeneratedAttribute private () =
    inherit A()

    new (generatorType: Type) = GeneratedAttribute()
    new (generatorType: Type, parameter: obj) = GeneratedAttribute()
    new (assemblyQualifiedName: string) = GeneratedAttribute() 
    new (assemblyQualifiedName: string, parameter: obj) = GeneratedAttribute() 

/// Provides a runtime name for members when it differs from the F# name.
/// The constructor accepts either an explicit array of parts,
/// or a single string, in which case it is assumed to be dot-separated.
[<Sealed; U(T.Class|||T.Interface|||T.Constructor|||T.Method|||T.Property|||T.Field|||T.Event|||T.Struct)>]
type NameAttribute private () =
    inherit A()

    /// Constructs a qualified name from a dot-separated string.
    new (name: string) = NameAttribute()

    /// Constructs an indexed field.
    new (index: int) = NameAttribute()

    [<Obsolete("Full names are no longer usable, specify a simple name.")>]
    new ([<ParamArray>] names: string []) = NameAttribute()

/// Specifies a TypeScript type for a Proxy or Stub type declaration, or for the
/// parameters and return value of a member translated to JavaScript.
[<Sealed; U(T.Class|||T.Struct|||T.Interface|||T.Enum|||T.GenericParameter|||T.Method|||T.Property|||T.Parameter|||T.ReturnValue)>]
type TypeAttribute private () =
    inherit A()

    /// On a type, occurrences of this or the proxied .NET type will be annotated with this TypeScript type.
    /// On a parameter, the return value, a method or a property, sets the TypeScript type
    /// of the parameter or the return value in the TypeScript output and declarations.
    /// Generic parameters can be referred to by name or as $0, $1, ...: class generics first, then method generics.
    new (tsType: string) = TypeAttribute()

/// Specifies that current Stub type or member is using an export of a JS module.
[<Sealed; U(T.Class|||T.Interface|||T.Method|||T.Property|||T.Field|||T.Event|||T.Struct)>]
type ImportAttribute private () =
    inherit A()

    /// Imports a single given named export from an ES6 module.
    new (export: string, from: string) = ImportAttribute()

    /// Imports the default export from an ES6 module.
    new (defaultFrom: string) = ImportAttribute()

/// Declares a type to be a proxy for another type, identified directly or
/// by using an assembly-qualified name.
[<Sealed; U(T.Class|||T.Interface|||T.Struct)>]
type ProxyAttribute private () =
    inherit A()

    /// Constructs a new proxy link using a type directly.
    new (proxiedType: Type) = ProxyAttribute()

    /// Constructs a new proxy link using an assembly-qualified name.
    new (assemblyQualifiedName: string) = ProxyAttribute()

    /// Constructs a new proxy link using a type directly and allows adding inherited interfaces.
    new (proxiedType: Type, interfaces: Type[]) = ProxyAttribute()

/// Declares a type to be a proxy for another type, identified directly or
/// by using an assembly-qualified name.
/// Proxy exists only for use in current project.
[<Sealed; U(T.Class|||T.Interface|||T.Struct)>]
type InternalProxyAttribute private () =
    inherit A()

    /// Constructs a new proxy link using a type directly.
    new (proxiedType: Type) = InternalProxyAttribute()

    /// Constructs a new proxy link using an assembly-qualified name.
    new (assemblyQualifiedName: string) = InternalProxyAttribute()

    /// Constructs a new proxy link using a type directly and allows adding inherited interfaces.
    new (proxiedType: Type, interfaces: Type[]) = InternalProxyAttribute()

/// Marks a server-side function to be invokable remotely from the client-side.
[<Sealed; U(T.Method|||T.Field)>]
type RemoteAttribute() =
    inherit A()

    new (path: string) = RemoteAttribute()

/// Annotates members with dependencies. The type passed to the constructor
/// must implement WebSharper.Core.Resources.IResource and a default constructor or constructor with provided parameters.
[<Sealed; U(T.Assembly|||T.Class|||T.Constructor|||T.Method|||T.Property|||T.Event|||T.Struct,
            AllowMultiple=true)>]
type RequireAttribute private () =
    inherit A()

    new (resourceType: Type) = RequireAttribute()
    new (resourceType: Type, [<ParamArray>] parameters: obj[]) = RequireAttribute()
    new (assemblyQualifiedName: string) = RequireAttribute()
    new (assemblyQualifiedName: string, [<ParamArray>] parameters: obj[]) = RequireAttribute()

/// Marks members that should be compiled by-name.
[<Sealed; U(T.Class|||T.Constructor|||T.Method|||T.Property|||T.Struct)>]
type StubAttribute() =
    inherit A()

/// Indicates the client-side remoting provider that should be used
/// by remote function calls in this assembly. The type passed to the
/// constructor must have three static methods as described by the
/// interface Remoting.IRemotingProvider.
[<Sealed; U(T.Assembly|||T.Class|||T.Method|||T.Struct)>]
type RemotingProviderAttribute private () =
    inherit A()

    new (remotingProviderType: Type) = RemotingProviderAttribute()
    new (remotingProviderType: Type, [<ParamArray>] parameters: obj) = RemotingProviderAttribute()
    new (assemblyQualifiedName: string) = RemotingProviderAttribute()
    new (assemblyQualifiedName: string, [<ParamArray>] parameters: obj) = RemotingProviderAttribute()

/// Adds automatic inlines to a property so that a missing JavaScript field
/// is converted to None, otherwise Some fieldValue.
[<Sealed; U(T.Class|||T.Property|||T.Field|||T.Struct)>]
type OptionalFieldAttribute() =
    inherit A()

/// Declares that when de/serializing this union type for external use
/// (eg. when parsing a [<Json>] sitelet action or writing a Sitelet.Content.JsonContent),
/// its fields must be tagged by their name rather than "$0" ... "$n".
/// Also determines how the cases are distinguished, instead of the default "$": <integer>.
[<Sealed; U(T.Class)>]
type NamedUnionCasesAttribute =
    inherit A

    /// The case is determined by a field named `discriminatorName`,
    /// which stores the CompiledName of the case.
    new (discriminatorName: string) = { inherit A() }

    /// The case is inferred from the field names. Every case must have at least one
    /// non-option-typed field whose name is unique across all cases of this union.
    new () = { inherit A() }

/// Defines the format used to de/serialize a DateTime field or union case argument.
/// The default is "o" (ISO 8601 round-trip format) for JSON serialization,
/// and "yyyy-MM-dd-HH.mm.ss" for URL parsing.
[<Sealed; U(T.Property, AllowMultiple = true)>]
type DateTimeFormatAttribute =
    inherit A

    /// Defines the format used to de/serialize a record or object field.
    new (format: string) = { inherit A() }

    /// Defines the format used to de/serialize the union case argument with the given name.
    new (argumentName: string, format: string) = { inherit A() }

/// Marks the entry point of a Single Page Application.
[<Sealed; U(T.Method)>]
type SPAEntryPointAttribute() = 
    inherit A()

/// Marks methods, properties and constructors for always including it in JavaScript output.
/// Includes the effect of JavaSctipt attribute.
[<Sealed; U(T.Assembly|||T.Class|||T.Interface|||T.Module|||T.Constructor|||T.Method|||T.Property|||T.Event|||T.Struct|||T.Parameter, AllowMultiple = true)>]
type JavaScriptExportAttribute() = 
    inherit A()
    
    /// Specify a type full name or file name (without path) to export in JavaScript.
    /// Use on assembly level.
    new (typeOrFile : string) = JavaScriptExportAttribute()

    /// Specify a type to export in JavaScript.
    /// Use on assembly level.
    new (exportType : Type) = JavaScriptExportAttribute()

/// Marks a type to be translated to have a prototype if it would not have one otherwise.
/// This is needed if you want to do type checks in client code against it.
[<Sealed; U(T.Class|||T.Struct)>]
type PrototypeAttribute() =
    inherit A()
    
    /// Prototype(true) is equivalent to Prototype().
    /// Prototype(false) forces to have no prototype, tranlating instance methods to static,
    /// usable only for sealed classes and F# unions and records.
    new (force: bool) = PrototypeAttribute()

/// Indicates the URL fragment parsed by this class or union case.
[<Sealed; U(T.Class ||| T.Property ||| T.Method, AllowMultiple = true)>]
type EndPointAttribute =
    inherit A

    /// Indicates the URL fragments parsed by this class or union case.
    new (endpoint: string) = { inherit A() } 

    /// Indicates the URL fragments parsed by this class or union case.
    /// If there are multiple arguments, first is the canonical form, used for writing links but all are parsed.
    new ([<ParamArray>] endpoints: string[]) = { inherit A() } 

    /// Indicates the URL fragments parsed by this class.
    /// `inheritRoute = false` allows re-specifying the full route instead of inheriting starting segment(s) from
    /// base class.
    new (endpoint: string, inheritRoute: bool) = { inherit A() } 

    /// Indicates the URL fragments parsed by this class.
    /// `order` specifies the parsing order.
    new (endpoint: string, order: int) = { inherit A() } 

    /// Indicates the URL fragments parsed by this class.
    /// `order` specifies the parsing order.
    /// `inheritRoute = false` allows re-specifying the full route instead of inheriting starting segment(s) from
    /// base class.
    new (endpoint: string, order: int, inheritRoute: bool) = { inherit A() } 

/// Indicates that a union case in an action type must only be mapped
/// for requests that use the given HTTP method(s).
/// Example: type Action = | [<Method "POST">] MyPostAction
[<Sealed; U(T.Class ||| T.Property ||| T.Method, AllowMultiple = true)>]
type MethodAttribute([<ParamArray>] methodName: string[]) =
    inherit A()

/// Indicates that a field or a union case argument must be parsed
/// from the request body as JSON, rather than from the URL path.
[<Sealed; U(T.Property ||| T.Field ||| T.Method, AllowMultiple = false)>]
type JsonAttribute =
    inherit A

    /// Indicates that a field must be parsed from the request's body as JSON.
    /// Example: type Action = { [<Json>] data : MyData }
    new() = { inherit A() }

    /// Indicates that the union case argument with the given name must be parsed
    /// from the request's body as JSON.
    /// Example: type Action = | [<Json "data">] MyAction of data: MyData
    new(argumentName: string) = { inherit A() }

/// Indicates that a field or union case argument must be parsed
/// from the request's query parameters, rather than from the URL path.
/// The value must be a primitive value, a DateTime, or an option thereof.
[<Sealed; U(T.Property ||| T.Field ||| T.Method, AllowMultiple = true)>]
type QueryAttribute =
    inherit A

    /// Indicates that a field must be parsed from the request's query parameters.
    /// Example: type Action = { [<Query>] someField : string }
    new() = { inherit A() }

    /// Indicates that the union case arguments with the given names must be parsed
    /// from the request's query parameters.
    /// Example: type Action = | [<Query "someField">] MyAction of someField: string
    new([<ParamArray>] argumentName: string[]) = { inherit A() }

/// Indicates that a field or union case argument must be parsed
/// from the request's body in form post syntax, ie. with the Content-Type
/// being either application/x-www-form-urlencoded or multipart/form-data.
/// The value must be a primitive value, a DateTime, or an option thereof.
[<Sealed; U(T.Property ||| T.Field ||| T.Class ||| T.Method, AllowMultiple = true)>]
type FormDataAttribute =
    inherit A

    /// Indicates that a field must be parsed from the request's query parameters.
    /// Example: type Action = { [<FormData>] someField: string }
    new() = { inherit A() }

    /// Indicates that the union case arguments with the given names must be parsed
    /// from the request's query parameters.
    /// Example: type Action = | [<FormData "someField">] MyAction of someField: string
    new([<ParamArray>] argumentName: string[]) = { inherit A() }

/// Indicates that the last field or union case argument parses all the remaining
/// path segments into a list or an array.
/// Example: type Action = | [<Wildcard>] MyAction of string * list<string>
[<Sealed; U(T.Property ||| T.Class ||| T.Field ||| T.Method)>]
type WildcardAttribute() =
    inherit A()

/// Marks the assembly as containing a source generator for a given file extension.
/// The generator type should implement the interface WebSharper.ISourceGenerator.
[<Sealed; U(T.Assembly, AllowMultiple = true)>]
type FSharpSourceGeneratorAttribute(fileExtension: string, generatorType: Type) =
    inherit A()

/// Marks a type provider assembly (the one with TypeProviderAssemblyAttribute) whose type
/// provider instances share no provided types or other mutable state, so the two type checks
/// of a WebSharper F# compilation can run it at the same time: the assembly is then emitted in
/// parallel with the WebSharper type check. The compiler recognizes the attribute by its full
/// name, so a type provider can declare its own WebSharper.ThreadSafeTypeProviderAttribute
/// instead of referencing WebSharper.
[<Sealed; U(T.Assembly)>]
type ThreadSafeTypeProviderAttribute() =
    inherit A()

/// Marks a feature that can add exported methods to page bundles.
[<Sealed; U(T.Method, AllowMultiple = true)>]
type RequireFeatureAttribute private () =
    inherit A()

    new (featureType: Type) = RequireFeatureAttribute()
    new (featureType: Type, parameter: obj) = RequireFeatureAttribute()
