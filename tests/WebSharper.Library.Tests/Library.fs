namespace WebSharper.Library.Tests

open WebSharper
open WebSharper.JavaScript

[<JavaScript>]
type Arith = 
    static member Add x y = x + y

    static member Concat (x: string) y = x + y

    static member DictAddAndLookup (x: string) =
        let d = System.Collections.Generic.Dictionary<string, int>()
        d.Add(x, 1)
        match d.TryGetValue(x) with
        | true, v -> v
        | false, _ -> 0

// #1751: the npm output has the files that the modules import
[<assembly: WebResource("helpers/embedded.js", "text/javascript")>]
[<assembly: WebResource("helpers/inner.js", "text/javascript")>]
do ()

[<JavaScript>]
module Imports =
    /// module values use the runtime
    let version = "1.0.0"

    /// embedded file importing another one
    [<Import("addTen", "./helpers/embedded.js")>]
    let addTen (x: int) = X<int>

    let addEleven x = addTen x + 1
