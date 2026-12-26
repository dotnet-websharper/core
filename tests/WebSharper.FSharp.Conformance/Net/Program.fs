module Program

[<EntryPoint>]
let main _ =
    // check.mjs reads UTF-8, the default is the code page of the console
    System.Console.OutputEncoding <- System.Text.UTF8Encoding(false)
    for line in Conformance.Runner.Run () do stdout.WriteLine line
    0
