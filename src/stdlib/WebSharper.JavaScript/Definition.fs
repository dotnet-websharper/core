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

module internal WebSharper.JavaScript.Definition

open WebSharper.InterfaceGenerator
open WebSharper.JavaScript

/// The JavaScript global properties and functions can be used with all the built-in JavaScript objects.
let Global =
    Namespace "WebSharper.JavaScript" [
        Class "console"
        |+> Static [
            "count" => !? T<string> ^-> T<unit>
            "dir" => T<obj> ^-> T<unit>
            Generic - fun t -> "error" => t ^-> T<unit>
            Generic - fun t -> "error" => t *+ T<obj> ^-> T<unit>
            "group" => T<string> *+ T<obj> ^-> T<unit>
            "groupEnd" => T<unit> ^-> T<unit>
            Generic - fun t -> "info" => t ^-> T<unit>
            Generic - fun t -> "info" => t *+ T<obj> ^-> T<unit>
            Generic - fun t -> "log" => t ^-> T<unit>
            Generic - fun t -> "log" => t *+ T<obj> ^-> T<unit>
            "profile" => T<string> ^-> T<unit>
            "profileEnd" => T<unit> ^-> T<unit>
            "time" => T<string> ^-> T<unit>
            "timeEnd" => T<string> ^-> T<unit>
            "trace" => T<unit> ^-> T<unit>
            Generic - fun t -> "warn" => t ^-> T<unit>
            Generic - fun t -> "warn" => t *+ T<obj> ^-> T<unit>
        ]
    ]

/// TypeScript types of the classes above that TypeScript knows by another name or not at all (as they are obsolete,
/// or not a single type in TypeScript). Every other type is written with its JavaScript name, which has to be declared
/// by the `lib.dom.d.ts` or `lib.esnext.d.ts` of TypeScript.
let TypeScriptTypes =
    dict [
        "console", "Console"
        "AnimationTimeLine", "AnimationTimeline"
        "BinaryFileReader", "FileReader"
        "CanvasElement", "HTMLCanvasElement"
        "CanvasPixelArray", "Uint8ClampedArray"
        "CanvasTextBaseLine", "CanvasTextBaseline"
        "CanvasTextDirection", "CanvasDirection"
        "ContextAttributes", "WebGLContextAttributes"
        "CustomElementsRegistry", "CustomElementRegistry"
        "DocumentTimeLine", "DocumentTimeline"
        "DocumentTimeLineOptions", "DocumentTimelineOptions"
        "ElementCreateOptions", "ElementCreationOptions"
        "EventSourceOptions", "EventSourceInit"
        "LineCap", "CanvasLineCap"
        "MouseWheelEvent", "WheelEvent"
        "OffScreenCanvas", "OffscreenCanvas"
        "Redirect", "RequestRedirect"
        "ResponseOptions", "ResponseInit"
        "TextFileReader", "FileReader"
        "Enum", "number"
        "FileReaderReadyState", "number"
        "WebSocketReadyState", "number"
        "Repetition", "string"
        "MediaStreamTrackContentHint", "string"
        "CompatMode", "string"
        "DesignMode", "string"
        "TimelinePhase", "string"
        for name in
            [
                "ApplicationCache"; "FileReader"; "HTMLMenuItemElement"; "MediaStreamTrackClass"; "MutableTimedTrack"; "Preload"; "ReadableStreamResult"; "Referrer"; "Style"
                "TimedTrack"; "TimedTrackCue"; "TimedTrackCueList"; "TrackType"; "UndoManager"; "WorkerNavigator"; "WorkerUtils"; "WorkerLocation"; "WorkerGlobalScope"; "SharedWorkerGlobalScope"
                "AbstractView"; "DocumentEvent"; "DocumentView"; "DOMConfiguration"; "DOMError"; "DOMErrorHandler"; "DOMImplementationList"; "DOMImplementationSource"; "DOMLocator"
                "Entity"; "EntityReference"; "MouseButtons"; "MutationEvent"; "MutationNameEvent"; "NameList"; "Notation"; "ScrollAnimateMode"; "TypeInfo"; "UserDataHandler"
            ] do
            name, "any"
    ]

let Assembly =
    let assembly =
        Assembly [
            yield! Ecma.Definition.Namespaces
            yield! Dom.Definition.Namespaces
            yield! Html5.Definition.Namespaces
            yield Global
        ]
    let setTypeScriptType (t: CodeModel.TypeDeclaration) =
        match t.TSType, TypeScriptTypes.TryGetValue t.Name with
        | None, (true, tsType) -> t.TSType <- Some tsType
        | _ -> ()
    let rec setOnClass (c: CodeModel.Class) =
        setTypeScriptType c
        c.NestedClasses |> List.iter setOnClass
        c.NestedInterfaces |> List.iter (fun i -> setTypeScriptType i)
    for ns in assembly.Namespaces do
        ns.Classes |> List.iter setOnClass
        ns.Interfaces |> List.iter (fun i -> setTypeScriptType i)
    assembly

[<Sealed>]
type DomExtension() =
    interface IExtension with
        member x.Assembly = Assembly

[<assembly: Extension(typeof<DomExtension>)>]
do ()
