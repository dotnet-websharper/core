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

namespace WebSharper.Web

open System

/// Manages user sessions in a web application.
type IUserSession =

    /// Check whether user sessions are currently available.
    abstract member IsAvailable : bool

    /// Retrieve the currently logged in user.
    abstract GetLoggedInUser : unit -> Async<option<string>>

    /// Retrieve the id of the currently logged in user, `None` if it was not set at login.
    /// The id is stored as the `NameIdentifier` claim.
    abstract GetLoggedInUserId : unit -> Async<option<string>>

    /// Log in the given user.
    /// Set `persistent` to true to persist the login indefinitely across browser sessions.
    abstract LoginUser : string * ?persistent: bool -> Async<unit>

    /// Log in the given user.
    /// Persist the login across browser sessions for the given amount of time.
    abstract LoginUser : string * duration: TimeSpan -> Async<unit>

    /// Log in the given user with an id, which can be read with `GetLoggedInUserId`.
    /// Set `persistent` to true to persist the login indefinitely across browser sessions.
    abstract LoginUser : string * userId: string * ?persistent: bool -> Async<unit>

    /// Log in the given user with an id, which can be read with `GetLoggedInUserId`.
    /// Persist the login across browser sessions for the given amount of time.
    abstract LoginUser : string * userId: string * duration: TimeSpan -> Async<unit>

    /// Log out the current user.
    abstract Logout : unit -> Async<unit>

open System.Runtime.CompilerServices
open System.Runtime.InteropServices

[<AutoOpen>]
module FSharpIUserSessionExtension =
    type IUserSession with
        static member NotAvailable =
            { new IUserSession with
                member this.IsAvailable = false
                member this.GetLoggedInUser() = async { return None }
                member this.GetLoggedInUserId() = async { return None }
                member this.LoginUser(name: string, ?persistent: bool) = async { return () }
                member this.LoginUser(name: string, duration: TimeSpan) = async { return () }
                member this.LoginUser(name: string, userId: string, ?persistent: bool) = async { return () }
                member this.LoginUser(name: string, userId: string, duration: TimeSpan) = async { return () }
                member this.Logout() = async { return () }
            }

[<Extension>]
type IUserSessionExtensions =

    [<Extension>]
    static member GetLoggedInUserAsync(this: IUserSession) =
        async { 
            let! u = this.GetLoggedInUser() 
            return
                match u with
                | Some u -> u
                | None -> null
        }
        |> Async.StartAsTask

    [<Extension>]
    static member GetLoggedInUserIdAsync(this: IUserSession) =
        async { 
            let! u = this.GetLoggedInUserId() 
            return Option.toObj u
        }
        |> Async.StartAsTask

    [<Extension>]
    static member LoginUserAsync(this: IUserSession, name, userId: string, [<Optional>] persistent: bool) =
        this.LoginUser(name, userId, persistent)
        |> Async.StartAsTask :> System.Threading.Tasks.Task

    [<Extension>]
    static member LoginUserAsync(this: IUserSession, name, userId: string, duration: TimeSpan) =
        this.LoginUser(name, userId, duration)
        |> Async.StartAsTask :> System.Threading.Tasks.Task

    [<Extension>]
    static member LoginUserAsync(this: IUserSession, name, [<Optional>] persistent: bool) =
        this.LoginUser(name, persistent)
        |> Async.StartAsTask :> System.Threading.Tasks.Task

    [<Extension>]
    static member LoginUserAsync(this: IUserSession, name, duration: TimeSpan) =
        this.LoginUser(name, duration)
        |> Async.StartAsTask :> System.Threading.Tasks.Task

    [<Extension>]
    static member LogoutAsync(this: IUserSession) =
        this.Logout()
        |> Async.StartAsTask :> System.Threading.Tasks.Task
