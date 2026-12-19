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

module internal WebSharper.Compiler.CSharp.Continuation
 
open WebSharper.Core.AST
open WebSharper.Compiler

module TaskMethod =
    let Start =  
        Method {
            MethodName = "Start"
            Parameters = []
            ReturnType = VoidType
            Generics = 0
        } |> NonGeneric 

    // This is a method on the Task proxy only
    let OnCompleted =
        Method {
            MethodName = "OnCompleted"
            Parameters = [FSharpFuncType (VoidType, VoidType)]
            ReturnType = VoidType
            Generics = 0
        } |> NonGeneric 
        
    // This is a method on the Task proxy only
    let RunContinuations =
        Method {
            MethodName = "RunContinuations"
            Parameters = []
            ReturnType = VoidType
            Generics = 0
        } |> NonGeneric 

    // This is a method on the Task proxy only
    let AwaitResult =
        Method {
            MethodName = "AwaitResult"
            Parameters = []
            ReturnType = NonGenericType Definitions.Obj
            Generics = 0
        } |> NonGeneric 
    
type CollectLabels() =
    inherit StatementVisitor()

    let mutable labels = ResizeArray()

    member private this.Labels = List.ofSeq labels

    override this.VisitLabeled (a, b) =
        labels.Add a
        this.VisitStatement b

    static member Collect (s: Statement) =
        let h = CollectLabels()
        h.VisitStatement s
        h.Labels

type AwaitTransformer() =
    inherit Transformer()

    override this.TransformAwait(a) =
        let awaited = Id.New "$await"
        let doneLabel = Id.New "$done"
        // OnCompleted starts the task if it was not started yet
        Sequential [
            NewVar(awaited, this.TransformExpression a)
            IgnoredStatementExpr <| Continuation(doneLabel, Var awaited)
            IgnoredStatementExpr <| Labeled(doneLabel, Empty)
            Call(Some (Var awaited), NonGeneric Definitions.Task, TaskMethod.AwaitResult, [])
        ]

type HasGotos() =
    inherit StatementVisitor()
    let mutable found = false

    member private this.Found = found

    override this.VisitGoto(_) = 
        found <- true
    
    override this.VisitContinue(a) =
        if Option.isSome a then found <- true

    override this.VisitContinuation(_,_) =
        found <- true

    override this.VisitYield(_) =
        found <- true

    override this.VisitStatement(s) =
        if not found then base.VisitStatement(s)

    override this.VisitExpression(e) =
        if not found then base.VisitExpression(e)
        
    static member Check s =
        let vis = HasGotos()
        vis.VisitStatement s
        vis.Found    

type CountLabels() =
    inherit StatementVisitor()
    let mutable count = 0

    member private this.Count = count

    override this.VisitLabeled(_, a) =
        count <- count + 1
        this.VisitStatement a

    static member Get a =
        let c = CountLabels()
        c.VisitStatement a
        c.Count

type FreeNestedGotos(?loopStart, ?loopEnd) =
    inherit StatementTransformer()

    member this.TransformFor(init, cond, incr, body, currentLabel) =
        let forStart = 
            match currentLabel with
            | Some l -> l
            | _ -> Id.New "$for"
        let forEnd = Id.New "$endfor"
        let forContinue = Id.New "$continuefor"
        Block [
            match init with Some i -> yield ExprStatement i | _ -> ()
            yield Labeled (forStart, Empty)
            match cond with Some c -> yield If (c, Empty, Goto forEnd) | _ -> ()    
            yield FreeNestedGotos(forContinue, forEnd).TransformStatement body
            yield Labeled(forContinue, Empty)
            match incr with Some i -> yield ExprStatement i | _ -> ()
            yield Goto forStart 
            yield Labeled (forEnd, Empty)
        ]

    override this.TransformFor(init, cond, incr, body) =
        if HasGotos.Check body then
            this.TransformFor(init, cond, incr, body, None)
        else For(init, cond, incr, body)

    override this.TransformLabeled(label, body) =
        match IgnoreStatementSourcePos body with
        | For (init, cond, incr, body) -> this.TransformFor(init, cond, incr, body, Some label)
        | _ -> base.TransformLabeled(label, body)  

    override this.TransformContinue label =
        match loopStart with
        | Some target when label.IsNone -> Goto target
        | _ -> Continue label

    override this.TransformBreak label =
        match loopEnd with
        | Some target when label.IsNone -> Goto target
        | _ -> Break label

    // TODO : current label check for while, dowhile
    override this.TransformWhile(cond, body) =
        if HasGotos.Check body then
            let whileStart = Id.New "$while"
            let whileEnd = Id.New "$endwhile"
            Block [
                Labeled (whileStart, Empty)
                If (cond, Empty, Goto whileEnd)
                FreeNestedGotos(whileStart, whileEnd).TransformStatement body
                Goto whileStart
                Labeled(whileEnd, Empty)
            ]
        else While(cond, body)

    override this.TransformDoWhile(body, cond) =
        if HasGotos.Check body then
            let whileStart = Id.New "$dowhile"
            let whileEnd = Id.New "$enddowhile"
            let whileContinue = Id.New "$continuedowhile"
            Block [
                Labeled (whileStart, Empty)
                FreeNestedGotos(whileContinue, whileEnd).TransformStatement body
                Labeled(whileContinue, Empty)
                If (cond, Goto whileStart, Empty)
                Labeled(whileEnd, Empty)
            ] 
        else DoWhile(body, cond)

    override this.TransformIf(cond, sThen, sElse) =
        let sThen = this.TransformStatement sThen
        let sElse = this.TransformStatement sElse
        if HasGotos.Check sThen || HasGotos.Check sElse then
            let elseStart = Id.New "$else"
            let endIf = Id.New "$endif"
            Block [
                If (cond, Empty, Goto elseStart)
                sThen
                Goto endIf
                Labeled(elseStart, sElse)
                Labeled(endIf, Empty)
            ]   
        else If(cond, sThen, sElse)

    override this.TransformSwitch(expression, cases) =
        if loopStart.IsNone && not (cases |> List.exists (snd >> HasGotos.Check)) then
            Switch(expression, cases)
        else
            let switchEnd = Id.New "$endswitch"
            let value = Id.New "$switch"
            let labels = cases |> List.map (fun _ -> Id.New "$case")
            let defaultLabel =
                List.zip cases labels |> List.tryPick (fun ((key, _), label) ->
                    if key.IsNone then Some label else None) |> Option.defaultValue switchEnd
            let transform = FreeNestedGotos(?loopStart = loopStart, loopEnd = switchEnd)
            Block [
                yield VarDeclaration(value, expression)
                for (key, _), label in List.zip cases labels do
                    match key with
                    | Some key -> yield If(Var value ^== key, Goto label, Empty)
                    | None -> ()
                yield Goto defaultLabel
                for (_, body), label in List.zip cases labels do
                    yield Labeled(label, Empty)
                    yield transform.TransformStatement body
                yield Labeled(switchEnd, Empty)
            ]

    override this.TransformYield(expr) =
        match expr with
        | Some e ->
            let yieldId = Id.New "$yield"
            Block [
                Continuation (yieldId, e)
                Labeled (yieldId, Empty)
            ]     
        | _ -> Yield None

    override this.TransformTryWith(body, e, catch) =
        let body = this.TransformStatement body
        let catch = this.TransformStatement catch
        if HasGotos.Check body || HasGotos.Check catch then
            let tryStart = Id.New "$try"
            Labeled(tryStart, TryWith(body, e, catch))
        else TryWith(body, e, catch)

    override this.TransformTryFinally(body, final) =
        let body = this.TransformStatement body
        let final = this.TransformStatement final
        if HasGotos.Check body || HasGotos.Check final then
            let tryStart = Id.New "$try"
//            let finallyStart = Id.New "$finally"
//            let caught = Id.New "$exc"
//            let e = Id.New "e"
//            Block [
//                VarDeclaration (caught, Undefined)
//                TryWith(this.TransformStatement body, Some e, VarSetStatement(caught, e))
//            ]
            Labeled(tryStart, 
                TryFinally(body, final)
//                TryFinally(this.TransformStatement body, Labeled(finallyStart, this.TransformStatement final))
            )
        else TryFinally(body, final)

//        if Option.isSome (HasGotos.Check trBody) || Option.isSome (HasGotos.Check trCatch) then
//            
//            P
//        else TryWith(trBody, e, trCatch)

type ExtractVarDeclarations() =
    inherit Transformer() 
    
    let vars = ResizeArray()

    member this.Vars = vars :> _ seq

    override this.TransformVarDeclaration(i, v) =
        vars.Add i
        ExprStatement (VarSet(i, this.TransformExpression v))

    override this.TransformLet(i, v, b) =
        vars.Add i
        Sequential [ VarSet(i, this.TransformExpression v); this.TransformExpression b ]

    override this.TransformFunction(a, arr, ret, b) =
        Function(a, arr, ret, b)
     
type State =
    | SingleState of ResizeArray<Statement>
    | Catch of option<Id> * Statement
    | Finally of Statement
    | MultState of ResizeArray<State>        

[<AbstractClass>]
type ContinuationTransformer(labels) =
    inherit StatementTransformer() 

    let labelLookup = dict (labels |> Seq.mapi (fun i l -> l, i + 1)) 
    let stateVar = Id.New "$state"
    let jumping = Id.New "$jumping"
    let topLabel = Id.New "$top"
    let localFunctions = ResizeArray()
    let mutable tryScope = 0

//    let mutable currentFinallyIndex = None
//    let mutable hasFinally = false
//    let pendingStateVar = Id.New "$stateAfterFinally"

    let gotoIndex i =
        let setState =
//            match currentFinallyIndex with
//            | Some fi ->
//                hasFinally <- true
//                ExprStatement <| Sequential [VarSet(pendingStateVar, Value (Int i)); VarSet(stateVar, Value (Int fi))]
//            | None -> 
            ExprStatement <| VarSet(stateVar, Value (Int i))
        Block [
            setState
            ExprStatement <| VarSet(jumping, Value (Bool true))
            Continue (Some topLabel)
        ]

    abstract Yield : Expression -> Statement

    member this.StateVar = stateVar
    
    member this.LocalFunctions = localFunctions :> _ seq

    member this.TryScope = tryScope

    override this.TransformGoto(a) =
        gotoIndex labelLookup.[a]

    override this.TransformContinuation(a, b) =
        Block [
            ExprStatement <| VarSet(stateVar, Value (Int labelLookup.[a]))
            ExprStatement <| VarSet(jumping, Value (Bool true))
            this.Yield b
        ]

    override this.TransformFuncDeclaration(f, args, thisVar, body, gen) =
        localFunctions.Add(FuncDeclaration(f, args, thisVar, body, gen))
        Empty
            
    member this.TransformMethodBodyInner(s: Statement) =
        let states = ResizeArray()
        let mutable nextIndex = 0
        let mutable lastState = ResizeArray()
        states.Add (SingleState lastState)
        let mutable currentScope = states
        let newState() =
            nextIndex <- nextIndex + 1
            lastState.Add (gotoIndex nextIndex)
            lastState <- ResizeArray() 
        let multScope inner =
            newState()
            let newScope = ResizeArray()
            newScope.Add(SingleState lastState)
            currentScope.Add (MultState newScope)
            let prevScope = currentScope
            currentScope <- newScope
            inner()
            currentScope <- prevScope
        let rec addStatements s =
            match IgnoreStatementSourcePos s with
            | Block ss ->
                for i in ss do
                    addStatements i 
            | Labeled(_, TryWith(body, e, catch)) ->
                multScope <| fun () ->
                    tryScope <- tryScope + 1
                    addStatements body
                    tryScope <- tryScope - 1
                    currentScope.Add (Catch (e, CombineStatements [ this.TransformStatement catch; gotoIndex (nextIndex + 1) ] ))
                newState()
                currentScope.Add (SingleState lastState)
            | Labeled(_, TryFinally(body, final)) ->
                multScope <| fun () ->
                    tryScope <- tryScope + 1
                    addStatements body
                    tryScope <- tryScope - 1
                    currentScope.Add (Finally (this.TransformStatement final))
            | Labeled (_, ls) ->
                newState()
                currentScope.Add (SingleState lastState)
                addStatements ls
            | _ -> 
                lastState.Add (this.TransformStatement s)
        addStatements s
        
        let startAndLast l =
            let rec sl acc r =
                match r with
                | [ x ] -> List.rev acc, x  
                | h :: t -> sl (h :: acc) t
                | _ -> failwith "list is empty"
            sl [] l
             
        let mutable i = -1
        let rec getSwitchCase st =
            match st with
            | SingleState s ->
                i <- i + 1
                [ Value (Int i) ], CombineStatements (List.ofSeq s)
            | MultState sl ->
                let last = sl.[sl.Count - 1]   
                let cases = [ for i in 0 .. sl.Count - 2 -> sl.[i] ]    
                match last with
                | Catch (e, catch) ->
                    let cases = cases |> List.map getSwitchCase  
                    (cases |> List.collect fst),
                    TryWith(
                        match cases with
                        | [_, b] -> b
                        | _ ->
                            Switch (Var stateVar, 
                                cases |> List.collect (fun (a, b) ->
                                    let s, l = startAndLast a
                                    (s |> List.map (fun v -> Some v, Empty)) @ [ Some l, b ]
                                )
                            )
                        , e, catch
                    )
                | Finally final ->
                    let cases = cases |> List.map getSwitchCase  
                    let indexes = cases |> List.collect fst
                    let staysInside =
                        Var jumping ^&& (Var stateVar ^>= List.head indexes) ^&& (Var stateVar ^<= List.last indexes)
                    (cases |> List.collect fst),
                    TryFinally(
                        match cases with
                        | [_, b] -> b
                        | _ ->
                            Switch (Var stateVar, 
                                cases |> List.collect (fun (a, b) ->
                                    let s, l = startAndLast a
                                    (s |> List.map (fun v -> Some v, Empty)) @ [ Some l, b ]
                                )
                            )
                        // Dispatching to another state in this try is not an exit from the try.
                        , If(staysInside, Empty, final)
                    )
                | _ -> failwith "impossible"
            | Catch _ -> failwith "unexpected: Catch case at root in continuation transformation" 
            | Finally _ -> failwith "unexpected: Finally case at root in continuation transformation" 
                    
        Block [
            VarDeclaration(jumping, Value (Bool false))
            Labeled (topLabel,
                While (Value (Bool true),
                    Block [
                        ExprStatement <| VarSet(jumping, Value (Bool false))
                        Switch (Var stateVar,
                            states |> List.ofSeq |> List.map getSwitchCase |> List.collect (fun (a, b) ->
                                let s, l = startAndLast a
                                (s |> List.map (fun v -> Some v, Empty)) @ [ Some l, b ]
                            )
                        )
                    ]
                )
            )
        ]

let enumeratorTy =
    TypeDefinition {
        Assembly = "WebSharper.StdLib"
        FullName = "WebSharper.Enumerator+T`2"
    }

type GeneratorTransformer(labels) =
    inherit ContinuationTransformer(labels)

    let en = Id.New "$enum"

    override this.Yield(value) =
        Block [
            ExprStatement <| ItemSet(Var en, Value (String "c"), value)
            Return (Value (Bool true))
        ]

    override this.TransformYield(_) =
        Return (Value (Bool false))

    member this.TransformMethodBody(s: Statement) =
        let extract = ExtractVarDeclarations()
        let inner =
            this.TransformMethodBodyInner s |> extract.TransformStatement

        Return <| Object [ 
            "GetEnumerator", MemberKind.Simple,
                Function ([], None, None,
                    Block [
                        yield VarDeclaration(en, CopyCtor(enumeratorTy, Object ["d", MemberKind.Simple, Function ([], None, None, Empty)])) // TODO: disposing iterators
                        yield VarDeclaration(this.StateVar, Value (Int 0))
                        yield! this.LocalFunctions
                        for v in extract.Vars do
                            yield VarDeclaration(v, Undefined)
                        yield ExprStatement <| ItemSet(Var en, Value (String "n"), Function ([], None, None, inner))
                        yield Return (Var en)
                    ]
                )
        ]

type TaskReturn =
    | ReturnsVoid
    | ReturnsTask
    | ReturnsResultTask

let addLastReturnIfNeeded v s =
    let rec endsWithReturn s =
        match IgnoreStatementSourcePos s with
        | Return _ -> true
        | Block ss -> endsWithReturn (List.last ss) 
        | _ -> false
    if endsWithReturn s then s else
        CombineStatements [ s; Return v ]

type AsyncTransformer(labels, returns) =
    inherit ContinuationTransformer(labels)

    let task = Id.New "$task"
    let run = Id.New "$run"

    override this.Yield(v) =
        Block [
            ExprStatement <| Call(Some v, NonGeneric Definitions.Task, TaskMethod.OnCompleted, [ Var run ])
            Return Undefined        
        ]

    override this.TransformReturn(a) =
        Block [
            if IgnoreExprSourcePos a <> Undefined then
                yield ExprStatement <| ItemSet(Var task, Value (String "result"), a)
            yield ExprStatement <| ItemSet(Var task, Value (String "status"), Value (Int (int System.Threading.Tasks.TaskStatus.RanToCompletion)))
            yield ExprStatement <| Call(Some (Var task), NonGeneric Definitions.Task, TaskMethod.RunContinuations, [])
            yield Return Undefined   
        ]

    override this.TransformThrow(a) =
        if this.TryScope = 0 then
            Block [
                if IgnoreExprSourcePos a <> Undefined then
                    yield ExprStatement <| ItemSet(Var task, Value (String "exc"), a)
                yield ExprStatement <| ItemSet(Var task, Value (String "status"), Value (Int (int System.Threading.Tasks.TaskStatus.Faulted)))
                yield ExprStatement <| Call(Some (Var task), NonGeneric Definitions.Task, TaskMethod.RunContinuations, [])
                yield Return Undefined
            ]
        else
            Throw(a)

    member this.TransformMethodBody(s: Statement) =
        let extract = ExtractVarDeclarations()
        let inner =
            this.TransformMethodBodyInner s |> extract.TransformStatement

        Block [
            yield VarDeclaration(task, 
                CopyCtor ((if returns = ReturnsResultTask then Definitions.Task1 else Definitions.Task), 
                    Object [
                        "status", MemberKind.Simple, Value (Int (int System.Threading.Tasks.TaskStatus.Running))
                        "continuations", MemberKind.Simple, NewArray []
                    ]))
            yield VarDeclaration(run, Undefined)
            yield VarDeclaration(this.StateVar, Value (Int 0))
            for v in extract.Vars do
                yield VarDeclaration(v, Undefined)
            yield! this.LocalFunctions
            yield ExprStatement <| VarSet(run, Function ([], None, None, inner))
            yield ExprStatement <| Appl (Var run, [], NonPure, Some 0)
            if returns <> ReturnsVoid then 
                yield Return (Var task)
        ]

type AsyncGeneratorTransformer(labels) =
    inherit ContinuationTransformer(labels)

    let en = Id.New "$enum"
    let task = Id.New "$task"
    let run = Id.New "$run"

    let completeTask result =
        Block [
            ExprStatement <| ItemSet(Var task, Value (String "result"), result)
            ExprStatement <| ItemSet(Var task, Value (String "status"), Value (Int (int System.Threading.Tasks.TaskStatus.RanToCompletion)))
            ExprStatement <| Call(Some (Var task), NonGeneric Definitions.Task, TaskMethod.RunContinuations, [])
            Return Undefined
        ]

    override this.Yield(v) =
        match IgnoreExprSourcePos v with
        | Var awaited when awaited.Name = Some "$await" ->
            Block [
                ExprStatement <| Call(Some v, NonGeneric Definitions.Task, TaskMethod.OnCompleted, [ Var run ])
                Return Undefined
            ]
        | _ ->
            CombineStatements [
                ExprStatement <| ItemSet(Var en, Value (String "Current"), v)
                completeTask (Value (Bool true))
            ]

    override this.TransformReturn(a) =
        completeTask a

    override this.TransformThrow(a) =
        if this.TryScope = 0 then
            Block [
                if IgnoreExprSourcePos a <> Undefined then
                    yield ExprStatement <| ItemSet(Var task, Value (String "exc"), a)
                yield ExprStatement <| ItemSet(Var task, Value (String "status"), Value (Int (int System.Threading.Tasks.TaskStatus.Faulted)))
                yield ExprStatement <| Call(Some (Var task), NonGeneric Definitions.Task, TaskMethod.RunContinuations, [])
                yield Return Undefined
            ]
        else
            Throw(a)

    member this.TransformMethodBody(s: Statement) =
        let extract = ExtractVarDeclarations()
        let inner =
            this.TransformMethodBodyInner s |> extract.TransformStatement

        Return <| Object [
            "GetAsyncEnumerator", MemberKind.Simple,
                Function ([], None, None,
                    Block [
                        // MoveNextAsync is added below: `any` for TypeScript
                        yield VarDeclaration(en, Cast(TSType.Any, Object [
                            "Current", MemberKind.Simple, Undefined
                            "DisposeAsync", MemberKind.Simple,
                                Function ([], None, None,
                                    Return <| CopyCtor (Definitions.Task, Object [
                                        "status", MemberKind.Simple, Value (Int (int System.Threading.Tasks.TaskStatus.RanToCompletion))
                                        "continuations", MemberKind.Simple, NewArray []
                                    ])
                                )
                        ]))
                        yield VarDeclaration(task, Undefined)
                        yield VarDeclaration(run, Undefined)
                        yield VarDeclaration(this.StateVar, Value (Int 0))
                        yield! this.LocalFunctions
                        for v in extract.Vars do
                            yield VarDeclaration(v, Undefined)
                        yield ExprStatement <| ItemSet(Var en, Value (String "MoveNextAsync"),
                            Function ([], None, None,
                                Block [
                                    yield ExprStatement <| VarSet(task,
                                        CopyCtor (Definitions.Task1, Object [
                                            "status", MemberKind.Simple, Value (Int (int System.Threading.Tasks.TaskStatus.Running))
                                            "continuations", MemberKind.Simple, NewArray []
                                        ]))
                                    yield ExprStatement <| VarSet(run, Function ([], None, None, inner))
                                    yield ExprStatement <| Appl (Var run, [], NonPure, Some 0)
                                    yield Return (Var task)
                                ]
                            ))
                        yield Return (Var en)
                    ]
                )
        ]

type GotoTransformer(labels) =
    inherit ContinuationTransformer(labels)

    override this.Yield(_) = failwith "GotoTransformer: unexpected yield"

    member this.TransformMethodBody(s: Statement) =
        let extract = ExtractVarDeclarations()
        let inner =
            this.TransformMethodBodyInner s |> extract.TransformStatement

        Block [
            yield VarDeclaration(this.StateVar, Value (Int 0))
            for v in extract.Vars do
                yield VarDeclaration(v, Undefined)
            yield! this.LocalFunctions
            yield inner
        ]

open WebSharper.Compiler

/// Checks for gotos and labeled continue, not counting yield statements
type HasJumps() =
    inherit StatementVisitor()
    let mutable found = false

    member private this.Found = found

    override this.VisitGoto(_) = found <- true
    override this.VisitContinue(a) = if Option.isSome a then found <- true
    override this.VisitContinuation(_,_) = found <- true

    static member Check s =
        let vis = HasJumps()
        vis.VisitStatement s
        vis.Found    

/// Translates a C# async method body to a JavaScript async function, `await` works on tasks
/// as they are thenable. The method returns `Task.FromAsync(async () => { ... })`, an async void
/// method ignores the task. Returns None when the body has jumps that need the state machine.
/// `boxed`: the result may be thenable itself, which `await` and promise resolution would unwrap,
/// so it is returned in an array.
let asyncToNative (returns: TaskReturn) (boxed: bool) (s: Statement) =
    let s = Scoping.forwardGotosToBreaks s
    if HasJumps.Check s || HasGotos.Check s then None else
    match returns with
    | ReturnsVoid ->
        Some (ExprStatement (CompilationHelpers.AsyncTask.ofBody false s))
    | ReturnsTask ->
        Some (Return (CompilationHelpers.AsyncTask.ofBody false s))
    | ReturnsResultTask ->
        Some (Return (CompilationHelpers.AsyncTask.ofBody boxed s))

/// Translates a C# iterator method body to a JavaScript generator function
/// enumerated by the runtime: yield return becomes yield, yield break return.
/// Disposing the enumerator runs the pending finally blocks like in .NET.
let iteratorToGenerator (s: Statement) =
    let tr =
        { new StatementTransformer() with
            override this.TransformYield(v) =
                match v with
                | Some v -> ExprStatement (YieldExpr (Some v, false))
                | None -> Return Undefined
        }
    let genFunc = FuncWithKind (FuncKind.Generator, Function ([], None, None, tr.TransformStatement s))
    Return (Appl (GlobalAccess (Address.Runtime "Iterate"), [ genFunc ], Pure, Some 1))

type private HasYield() =
    inherit StatementVisitor()
    let mutable found = false

    override this.VisitYield _ = found <- true

    member this.Found = found

    static member Check s =
        let vis = HasYield()
        vis.VisitStatement s
        vis.Found

/// Finds the variables of a set that are changed, not counting setting the default value of a parameter
type private ChangedVars(vars: System.Collections.Generic.HashSet<Id>) =
    inherit Visitor()
    let changed = System.Collections.Generic.HashSet<Id>()

    let add e =
        match IgnoreExprSourcePos e with
        | Var v when vars.Contains v -> changed.Add v |> ignore
        | _ -> ()

    member this.Changed = changed

    override this.VisitVarSet(v, value) =
        match IgnoreExprSourcePos value with
        | Conditional (c, _, Var x) when x = v && (match IgnoreExprSourcePos c with Binary (Var y, BinaryOperator.``===``, Undefined) -> y = v | _ -> false) -> ()
        | _ -> add (Var v)
        base.VisitVarSet(v, value)

    override this.VisitMutatingBinary(a, op, b) =
        add a
        base.VisitMutatingBinary(a, op, b)

    override this.VisitMutatingUnary(op, a) =
        add a
        base.VisitMutatingUnary(op, a)

/// Each enumeration of an iterator starts from the values of the parameters at the call:
/// copies the parameters the body changes
let private copyChangedParameters (parameters: Id list) (s: Statement) =
    let v = ChangedVars(System.Collections.Generic.HashSet parameters)
    v.VisitStatement s
    if v.Changed.Count = 0 then s else
    let copies = parameters |> List.filter v.Changed.Contains |> List.map (fun p -> p, Id.New(?name = p.Name, ?typ = p.VarType))
    CombineStatements [
        for p, c in copies -> VarDeclaration(c, Var p)
        yield ReplaceIds(dict copies).TransformStatement s
    ]

/// Translates the body of a C# method or local function that has `yield` and returns
/// `IEnumerable<T>`, `IEnumerable`, `IEnumerator<T>`, `IEnumerator` or `IAsyncEnumerable<T>`.
/// Returns None for any other body.
let rec iteratorBody (returnType: Type) (parameters: Id list) (s: Statement) =
    let returnTypeName =
        match returnType with
        | ConcreteType ct when ct.Entity.Value.Assembly = "netstandard" -> ct.Entity.Value.FullName
        | _ -> ""
    if not (HasYield.Check s) then None else
    match returnTypeName with
    | "System.Collections.Generic.IEnumerator`1" | "System.Collections.IEnumerator" ->
        // the enumerator of the sequence: the body runs at the first MoveNext
        let seqType = NonGenericType (TypeDefinition { Assembly = "netstandard"; FullName = "System.Collections.IEnumerable" })
        iteratorBody seqType [] s |> Option.map (function
            | Return e -> Return (Appl(ItemGet(e, Value (String "GetEnumerator"), Pure), [], NonPure, Some 0))
            | b -> failwithf "Unexpected iterator body: %A" b
        )
    | "System.Collections.Generic.IAsyncEnumerable`1" ->
        let s = copyChangedParameters parameters s
        let b =
            s |> addLastReturnIfNeeded (Value (Bool false))
            |> AwaitTransformer().TransformStatement
            |> BreakStatement
            |> Scoping.fix
            |> FreeNestedGotos().TransformStatement
        Some (AsyncGeneratorTransformer(CollectLabels.Collect b).TransformMethodBody(b))
    | "System.Collections.Generic.IEnumerable`1" | "System.Collections.IEnumerable" ->
        let s = copyChangedParameters parameters s
        let noForwardGotos = Scoping.forwardGotosToBreaks s
        if not (HasJumps.Check noForwardGotos) then
            Some (iteratorToGenerator noForwardGotos)
        else
            let b = 
                s |> addLastReturnIfNeeded (Value (Bool false))
                |> Scoping.fix
                |> FreeNestedGotos().TransformStatement
            Some (GeneratorTransformer(CollectLabels.Collect b).TransformMethodBody(b))
    | _ -> None

let eliminateGotos s =
    if HasGotos.Check s then 
        let g =
            s |> BreakStatement
            |> addLastReturnIfNeeded Undefined
            |> FreeNestedGotos().TransformStatement
        g |> GotoTransformer(CollectLabels.Collect g).TransformMethodBody
    else
        s
