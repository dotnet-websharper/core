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

module WebSharper.Core.JavaScript.Lexer

#nowarn "86"

type Keyword =
    | ``break`` = 0
    | ``case`` = 1
    | ``catch`` = 2
    | ``continue`` = 3
    | ``debugger`` = 4
    | ``default`` = 5
    | ``delete`` = 6
    | ``do`` = 7
    | ``else`` = 8
    | ``false`` = 9
    | ``finally`` = 10
    | ``for`` = 11
    | ``function`` = 12
    | ``if`` = 13
    | ``in`` = 14
    | ``instanceof`` = 15
    | ``new`` = 16
    | ``null`` = 17
    | ``return`` = 18
    | ``switch`` = 19
    | ``this`` = 20
    | ``throw`` = 21
    | ``true`` = 22
    | ``try`` = 23
    | ``typeof`` = 24
    | ``var`` = 25
    | ``void`` = 26
    | ``while`` = 27
    | ``with`` = 28
    | ``import`` = 29
    | ``const`` = 30
    | ``class`` = 31
    | ``super`` = 32

type Symbol =
    | ``{`` = 0
    | ``}`` = 1
    | ``(`` = 2
    | ``)`` = 3
    | ``[`` = 4
    | ``]`` = 5
    | ``.`` = 6
    | ``;`` = 7
    | ``,`` = 8
    | ``<`` = 9
    | ``>`` = 10
    | ``<=`` = 11
    | ``>=`` = 12
    | ``==`` = 13
    | ``!=`` = 14
    | ``===`` = 15
    | ``!==`` = 16
    | ``+`` = 17
    | ``-`` = 18
    | ``*`` = 19
    | ``%`` = 20
    | ``/`` = 21
    | ``++`` = 22
    | ``--`` = 23
    | ``<<`` = 24
    | ``>>`` = 25
    | ``>>>`` = 26
    | ``&`` = 27
    | ``|`` = 28
    | ``^`` = 29
    | ``!`` = 30
    | ``~`` = 31
    | ``&&`` = 32
    | ``||`` = 33
    | ``?`` = 34
    | ``:`` = 35
    | ``=`` = 36
    | ``+=`` = 37
    | ``-=`` = 38
    | ``*=`` = 39
    | ``%=`` = 40
    | ``/=`` = 41
    | ``<<=`` = 42
    | ``>>=`` = 43
    | ``>>>=`` = 44
    | ``&=`` = 45
    | ``|=`` = 46
    | ``^=`` = 47
    | ``**`` = 48
    | ``=>`` = 49
    | ``??`` = 50
    | ``??=`` = 51
    | ``?.`` = 52
    | ``...`` = 53
    | ``**=`` = 54
    | ``&&=`` = 55
    | ``||=`` = 56

type Lexeme =
    | EndOfInput
    | Identifier of string
    | NumericLiteral of string
    /// Name of a private class member `#name`, without the `#`
    | PrivateName of string
    | Punctuator of Symbol
    | RegexLiteral of string
    | ReservedWord of Keyword
    | StringLiteral of string
    /// Part of a template literal: the value with escape sequences replaced (None if one of them is invalid,
    /// which is allowed in tagged templates), the source text, and if it is the end of the literal
    | TemplateString of value: option<string> * raw: string * isEnd: bool

    override this.ToString() =
        match this with
        | EndOfInput -> "#eof"
        | Identifier id -> id
        | NumericLiteral x -> x
        | PrivateName x -> "#" + x
        | Punctuator x -> string x
        | RegexLiteral x -> x
        | ReservedWord x -> string x
        | StringLiteral x -> System.String.Format("\"{0}\"", x)
        | TemplateString (_, x, t) -> System.String.Format("`{0}{1}", x, if t then "`" else "${")

type Column = int
type Line = int

type IToken =
    abstract member Lexeme : Lexeme
    abstract member Line : Line
    abstract member Column : Column
    abstract member FollowsLineTerminator : bool

[<Struct>]
type Token(lexeme: Lexeme, line: Line, column: Column, parsedLT: bool) =
    interface IToken with
        member this.Lexeme = lexeme
        member this.Line = line
        member this.Column = column
        member this.FollowsLineTerminator = parsedLT

type State =
    {
        buffer : System.Text.StringBuilder
        reader : System.IO.TextReader
        mutable allowRE : bool
        mutable column : Column
        mutable line : Line
        mutable parsedLT : bool
        /// A character read but given back, used for two character lookahead
        mutable pushback : option<char>
        /// Collects the characters read, for the source text of template literals
        mutable raw : option<System.Text.StringBuilder>
    }

let peek s =
    match s.pushback with
    | Some c -> int c
    | None -> s.reader.Peek()
let push s (c: char) = s.buffer.Append c |> ignore
let isRegexAllowed s = s.allowRE
let parseLine s = s.parsedLT <- true

let unskip s (c: char) =
    s.pushback <- Some c
    s.column <- s.column - 1

let skip s =
    match s.pushback with
    | Some c ->
        s.pushback <- None
        s.column <- s.column + 1
        int c
    | None ->
    let c = s.reader.Read()
    match s.raw with
    | Some raw when c <> -1 -> raw.Append(char c) |> ignore
    | _ -> ()
    match c with
    | -1 ->
        -1
    | 10 ->
        s.line <- s.line + 1
        s.column <- 1
        10
    | c ->
        s.column <- s.column + 1
        c

let read s =
    match skip s with
    | -1 -> -1
    | c -> push s (char c); c

let pop s =
    let b = s.buffer
    let v = b.ToString()
    b.Remove(0, b.Length) |> ignore
    v

exception LexerError of Line * Column * string

let error s m =
    raise (LexerError (s.line, s.column, m))

let isLineTerminator c =
    match c with
    | '\r' | '\n' | '\u2028' | '\u2029' -> true
    | _ -> false

type UC = System.Globalization.UnicodeCategory

let isWhiteSpace c =
    match c with
    | '\t' | '\v' | '\f' | ' ' | '\u00A0' | '\uFEFF' -> true
    | c when c > '\xFF' ->
        match System.Char.GetUnicodeCategory (char c) with
        | UC.SpaceSeparator -> true
        | _ -> false
    | _ ->
        false

let isIdStart c =
    match c with
    | '$' | '_' ->
        true
    | c when c >= 'a' && c <= 'z'
             || c >= 'A' && c <= 'Z' ->
        true
    | c when c > '\xFF' ->
        match System.Char.GetUnicodeCategory c with
        | UC.UppercaseLetter
        | UC.LowercaseLetter
        | UC.TitlecaseLetter
        | UC.ModifierLetter
        | UC.OtherLetter
        | UC.LetterNumber ->
            true
        | _ ->
            false
    | _ ->
        false

let isIdPart c =
    match c with
    | c when c >= '0' && c <= '9' -> true
    | c when isIdStart c -> true
    | '\u200D' | '\u000c' -> true
    | c when c >= '\xFF' ->
        match System.Char.GetUnicodeCategory c with
        | UC.NonSpacingMark
        | UC.SpacingCombiningMark
        | UC.DecimalDigitNumber
        | UC.ConnectorPunctuation ->
            true
        | _ ->
            false
    | _ ->
        false

type Kind =
    | Digit = 0
    | EOF = 1
    | IdStart = 2
    | Line = 3
    | Space = 4
    | Unacceptable = 5
    | ``!`` = 6
    | ``"`` = 7
    | ``%`` = 8
    | ``&`` = 9
    | ``'`` = 10
    | ``(`` = 11
    | ``)`` = 12
    | ``*`` = 13
    | ``+`` = 14
    | ``,`` = 15
    | ``-`` = 16
    | ``.`` = 17
    | ``/`` = 18
    | ``:`` = 19
    | ``;`` = 20
    | ``<`` = 21
    | ``=`` = 22
    | ``>`` = 23
    | ``?`` = 24
    | ``[`` = 25
    | ``\`` = 26
    | ``]`` = 27
    | ``^`` = 28
    | ``{`` = 29
    | ``|`` = 30
    | ``}`` = 31
    | ``~`` = 32
    | Backtick = 33

let parseKind c =
    if c = -1 then Kind.EOF else
        match char c with
        | '!' -> Kind.``!``
        | '"' -> Kind.``"``
        | '%' -> Kind.``%``
        | '&' -> Kind.``&``
        | '\'' -> Kind.``'``
        | '(' -> Kind.``(``
        | ')' -> Kind.``)``
        | '*' -> Kind.``*``
        | '+' -> Kind.``+``
        | ',' -> Kind.``,``
        | '-' -> Kind.``-``
        | '.' -> Kind.``.``
        | '/' -> Kind.``/``
        | ':' -> Kind.``:``
        | ';' -> Kind.``;``
        | '<' -> Kind.``<``
        | '=' -> Kind.``=``
        | '>' -> Kind.``>``
        | '?' -> Kind.``?``
        | '[' -> Kind.``[``
        | '\\' -> Kind.``\``
        | ']' -> Kind.``]``
        | '^' -> Kind.``^``
        | '{' -> Kind.``{``
        | '|' -> Kind.``|``
        | '}' -> Kind.``}``
        | '~' -> Kind.``~``
        | '`' -> Kind.Backtick
        | '\t' | '\v' | '\f' | ' ' ->
            Kind.Space
        | '\r' | '\n' ->
            Kind.Line
        | c ->
            match c with
            | c when c >= '0' && c <= '9' -> Kind.Digit
            | c when isIdStart c -> Kind.IdStart
            | c when isWhiteSpace c -> Kind.Space
            | c when isLineTerminator c -> Kind.Line
            | _ -> Kind.Unacceptable

let toChar s i =
    match i with
    | -1 -> error s "Unexpected end of input."
    | _ -> char i

let peekChar s = toChar s (peek s)
/// The next character, or '\000' at the end of the input, where a punctuator may end
let peekCharOrEnd s = match peek s with -1 -> '\000' | i -> char i
let skipChar s = toChar s (skip s)
let readChar s = toChar s (read s)

let skipMultiLineComment s =
    let rec loop afterStar =
        match skipChar s with
        | '/' when afterStar -> ()
        | c -> loop (c = '*')
    loop false

let skipSingleLineComment s =
    let rec loop () =
        match peek s with
        | -1 -> ()
        | i ->
            if not (isLineTerminator (char i)) then
                skip s |> ignore
                loop ()
    loop ()

let isHexDigit c =
    c >= '0' && c <= '9'
    || c >= 'a' && c <= 'f'
    || c >= 'A' && c <= 'F'

/// Reads the given number of hexadecimal digits, None if there are fewer
let tryReadHexDigits count s =
    let rec loop count value =
        if count = 0 then Some value else
        match peek s with
        | i when i <> -1 && isHexDigit (char i) ->
            skip s |> ignore
            loop (count - 1) ((value <<< 4) + System.Convert.ToInt32(string (char i), 16))
        | _ -> None
    loop count 0

/// Reads the rest of an escape sequence after `\u`: `XXXX` or `{X...}`
let tryReadUnicodeEscapeSequence s =
    if peek s = int '{' then
        skip s |> ignore
        let rec loop value =
            match tryReadHexDigits 1 s with
            | Some d ->
                let value = (value <<< 4) + d
                if value > 0x10FFFF then false
                elif peek s = int '}' then
                    skip s |> ignore
                    if value < 0x10000 then push s (char value)
                    else System.Char.ConvertFromUtf32 value |> Seq.iter (push s)
                    true
                else loop value
            | None -> false
        loop 0
    else
        match tryReadHexDigits 4 s with
        | Some c -> push s (char c); true
        | None -> false

let readUnicodeEscapeSequence s =
    if not (tryReadUnicodeEscapeSequence s) then error s "Invalid Unicode escape sequence."

/// Reads the rest of an escape sequence after `\`, false if it is not valid
let tryReadEscapeSequence s =
    let push s c = push s c; true
    match skipChar s with
    | 'b' -> push s '\b'
    | 'f' -> push s '\f'
    | 'n' -> push s '\n'
    | 'r' -> push s '\r'
    | 't' -> push s '\t'
    | 'u' -> tryReadUnicodeEscapeSequence s
    | 'v' -> push s '\v'
    | 'x' ->
        match tryReadHexDigits 2 s with
        | Some c -> push s (char c)
        | None -> false
    | '0' ->
        match peek s with
        | i when i >= int '0' && i <= int '9' -> false
        | _ -> push s '\000'
    | '\r' ->
        if peek s = 10 then skip s |> ignore
        true
    | c when c >= '1' && c <= '9' -> false
    | c when isLineTerminator c -> true
    | c -> push s c

let readEscapeSequence s =
    if not (tryReadEscapeSequence s) then error s "Invalid escape sequence."

let lexDoubleQuotedString s =
    let rec loop () =
        match peekChar s with
        | '"' ->
            skip s |> ignore
            StringLiteral (pop s)
        | '\\' ->
            skip s |> ignore
            readEscapeSequence s
            loop ()
        | c when isLineTerminator c ->
            error s "Unexpected LineTerminator in string literal."
        | i ->
            read s |> ignore
            loop ()
    loop ()

let lexSingleQuotedString s =
    let rec loop () =
        match peekChar s with
        | '\'' ->
            skip s |> ignore
            StringLiteral (pop s)
        | '\\' ->
            skip s |> ignore
            readEscapeSequence s
            loop ()
        | c when isLineTerminator c ->
            error s "Unexpected line terminator in string literal."
        | _ ->
            read s |> ignore
            loop ()
    loop ()

let private readManyWithSeparators isDigit s =
    let rec loop lastWasSep =
        match peek s with
        | i when i = int '_' ->
            if lastWasSep then error s "Invalid numeric separator."
            read s |> ignore
            match peek s with
            | j when j <> -1 && isDigit (char j) -> loop false
            | _ -> error s "Invalid numeric separator."
        | i when i <> -1 && isDigit (char i) ->
            read s |> ignore
            loop false
        | _ -> ()
    loop false

let readManyDecimalDigits s =
    readManyWithSeparators (fun c -> c >= '0' && c <= '9') s

let readExponentPart s =
    match peek s with
    | -1 -> ()
    | i ->
        match char i with
        | 'e' | 'E' ->
            read s |> ignore
            match readChar s with
            | '+' | '-' ->
                match read s with
                | i when i >= int '0' && i <= int '9' ->
                    readManyDecimalDigits s
                | _ ->
                    error s "Invalid numeric literal."
            | c when c >= '0' && c <= '9' ->
                readManyDecimalDigits s
            | _ ->
                error s "Invalid numeric literal."
        | _ ->
            ()

let readDecimalLiteralTail s =
    match peek s with
    | i when i = int '.' ->
        read s |> ignore
        readManyDecimalDigits s
    | _ ->
        ()
    readExponentPart s

let lexAfterZero s =
    match peek s with
    | -1 -> NumericLiteral (pop s)
    | i ->
        match char i with
        | 'x' | 'X' ->
            read s |> ignore
            match peek s with
            | j when j <> -1 && isHexDigit (char j) ->
                read s |> ignore
                readManyWithSeparators isHexDigit s
            | _ -> error s "Invalid hexadecimal integer literal."
            match peek s with
            | i when i = int 'n' ->
                read s |> ignore
                NumericLiteral (pop s)
            | _ ->
                NumericLiteral (pop s)
        | 'b' | 'B' ->
            read s |> ignore
            match peek s with
            | j when j <> -1 && (char j = '0' || char j = '1') ->
                read s |> ignore
                readManyWithSeparators (fun c -> c = '0' || c = '1') s
                match peek s with
                | i when i = int 'n' ->
                    read s |> ignore
                    NumericLiteral (pop s)
                | _ ->
                    NumericLiteral (pop s)
            | _ ->
                error s "Invalid binary integer literal."
        | 'o' | 'O' ->
            read s |> ignore
            match peek s with
            | j when j <> -1 && (char j >= '0' && char j <= '7') ->
                read s |> ignore
                readManyWithSeparators (fun c -> c >= '0' && c <= '7') s
                match peek s with
                | i when i = int 'n' ->
                    read s |> ignore
                    NumericLiteral (pop s)
                | _ ->
                    NumericLiteral (pop s)
            | _ ->
                error s "Invalid octal integer literal."
        | 'n' ->
            read s |> ignore
            NumericLiteral (pop s)
        | c when c >= '0' && c <= '9' ->
            error s "Invalid integer literal."
        | '.' | 'E' | 'e' ->
            readDecimalLiteralTail s
            NumericLiteral (pop s)
        | _ ->
            NumericLiteral (pop s)

let lexAfterNonZeroDigit s =
    readManyDecimalDigits s
    match peek s with
    | i when i = int 'n' ->
        read s |> ignore
        NumericLiteral (pop s)
    | _ ->
        readDecimalLiteralTail s
        NumericLiteral (pop s)

let lexAfterDot s =
    match peek s with
    | i when i >= int '0' && i <= int '9' ->
        push s '.'
        read s |> ignore
        readManyDecimalDigits s
        readExponentPart s
        NumericLiteral (pop s)
    | i when i = int '.' ->
        skip s |> ignore
        match peek s with
        | i when i = int '.' ->
            skip s |> ignore
            Punctuator Symbol.``...``
        | _ ->
            error s "Unexpected '..'."
    | _ ->
        Punctuator Symbol.``.``

/// Reads a template literal part after "`" or after the "}" closing a substitution
let lexTemplatePart s =
    let raw = System.Text.StringBuilder()
    let part isValid isEnd =
        let raw = raw.ToString(0, raw.Length - (if isEnd then 1 else 2)).Replace("\r\n", "\n").Replace('\r', '\n')
        let value = pop s
        TemplateString ((if isValid then Some value else None), raw, isEnd)
    let rec loop isValid =
        match skipChar s with
        | '`' -> part isValid true
        | '$' when peek s = int '{' ->
            skip s |> ignore
            part isValid false
        | '\\' ->
            loop (tryReadEscapeSequence s && isValid)
        | '\r' ->
            // line terminators in templates are normalized to \n
            if peek s = 10 then skip s |> ignore
            push s '\n'
            loop isValid
        | c ->
            push s c
            loop isValid
    s.raw <- Some raw
    try loop true
    finally s.raw <- None

let readRxEscape s =
    match readChar s with
    | c when isLineTerminator c ->
        error s "Unexpected line terminator in a \
            regular expression literal."
    | _ ->
        ()

let readRxClass s =
    let rec loop () =
        match readChar s with
        | ']' -> ()
        | '\\' -> readRxEscape s; loop ()
        | c when isLineTerminator c ->
            error s "Unexpected line terminator in a \
                regular expression literal."
        | _ ->
            loop ()
    loop ()

let readRxFirstChar s =
    match readChar s with
    | '[' -> readRxClass s
    | '\\' -> readRxEscape s
    | c when isLineTerminator c ->
        error s "Unexpected line terminator in a \
            regular expression literal."
    | _ -> ()

let readRxChars s =
    let rec loop () =
        match readChar s with
        | '\\' -> readRxEscape s; loop ()
        | '[' -> readRxClass s; loop ()
        | '/' -> ()
        | c when isLineTerminator c ->
            error s "Unexpected line terminator in a \
                regular expression literal."
        | _ ->
            loop ()
    loop ()

let readRxFlags s =
    let rec loop () =
        match peek s with
        | -1 ->
            ()
        | i when isIdPart (char i) ->
            read s |> ignore
            loop ()
        | _ ->
            ()
    loop ()

let lexRegexLiteral s =
    push s '/'
    readRxFirstChar s
    readRxChars s
    readRxFlags s
    RegexLiteral (pop s)

let parseIdentifierName id =
    match id with
    | "break" -> ReservedWord Keyword.``break``
    | "case" -> ReservedWord Keyword.``case``
    | "catch" -> ReservedWord Keyword.``catch``
    | "continue" -> ReservedWord Keyword.``continue``
    | "debugger" -> ReservedWord Keyword.``debugger``
    | "default" -> ReservedWord Keyword.``default``
    | "delete" -> ReservedWord Keyword.``delete``
    | "do" -> ReservedWord Keyword.``do``
    | "else" -> ReservedWord Keyword.``else``
    | "false" -> ReservedWord Keyword.``false``
    | "finally" -> ReservedWord Keyword.``finally``
    | "for" -> ReservedWord Keyword.``for``
    | "function" -> ReservedWord Keyword.``function``
    | "if" -> ReservedWord Keyword.``if``
    | "in" -> ReservedWord Keyword.``in``
    | "instanceof" -> ReservedWord Keyword.``instanceof``
    | "new" -> ReservedWord Keyword.``new``
    | "null" -> ReservedWord Keyword.``null``
    | "return" -> ReservedWord Keyword.``return``
    | "switch" -> ReservedWord Keyword.``switch``
    | "this" -> ReservedWord Keyword.``this``
    | "throw" -> ReservedWord Keyword.``throw``
    | "true" -> ReservedWord Keyword.``true``
    | "try" -> ReservedWord Keyword.``try``
    | "typeof" -> ReservedWord Keyword.``typeof``
    | "var" -> ReservedWord Keyword.``var``
    | "void" -> ReservedWord Keyword.``void``
    | "while" -> ReservedWord Keyword.``while``
    | "with" -> ReservedWord Keyword.``with``
    | "import" -> ReservedWord Keyword.``import``
    | "const" -> ReservedWord Keyword.``const``
    | "class" -> ReservedWord Keyword.``class``
    | "super" -> ReservedWord Keyword.``super``
    | _ -> Identifier id

let lexIdentifierName allowKeywords s =
    let rec loop () =
        match peek s with
        | -1 ->
            ()
        | i ->
            match char i with
            | '\\' ->
                skip s |> ignore
                match skipChar s with
                | 'u' ->
                    readUnicodeEscapeSequence s
                    loop ()
                | _ ->
                    error s "Invalid escape sequence."
            | c when isIdPart c ->
                read s |> ignore
                loop ()
            | _ ->
                ()
    loop ()
    let id = pop s
    if allowKeywords then
        parseIdentifierName id
    else
        Identifier id

let lexToken s =
    let rec loop () =
        let c = peek s
        match parseKind c with
        | Kind.Digit ->
            read s |> ignore
            if c = int '0' then
                lexAfterZero s
            else
                lexAfterNonZeroDigit s
        | Kind.EOF ->
            EndOfInput
        | Kind.IdStart ->
            read s |> ignore
            lexIdentifierName true s
        | Kind.Line ->
            match char c with
            | '\r' ->
                skip s |> ignore
                match peek s with
                | 10 -> skip s |> ignore
                | _ -> ()
            | _ ->
                skip s |> ignore
            parseLine s
            loop ()
        | Kind.Space ->
            skip s |> ignore
            loop ()
        | Kind.``!`` ->
            skip s |> ignore
            match peekCharOrEnd s with
            | '=' ->
                skip s |> ignore
                match peekCharOrEnd s with
                | '=' ->
                    skip s |> ignore
                    Punctuator Symbol.``!==``
                | _ ->
                    Punctuator Symbol.``!=``
            | _ ->
                Punctuator Symbol.``!``
        | Kind.``"`` ->
            skip s |> ignore
            lexDoubleQuotedString s
        | Kind.``%`` ->
            skip s |> ignore
            match peekCharOrEnd s with
            | '=' ->
                skip s |> ignore
                Punctuator Symbol.``%=``
            | _ ->
                Punctuator Symbol.``%``
        | Kind.``&`` ->
            skip s |> ignore
            match peekCharOrEnd s with
            | '=' ->
                skip s |> ignore
                Punctuator Symbol.``&=``
            | '&' ->
                skip s |> ignore
                match peek s with
                | i when i = int '=' ->
                    skip s |> ignore
                    Punctuator Symbol.``&&=``
                | _ ->
                    Punctuator Symbol.``&&``
            | _ ->
                Punctuator Symbol.``&``
        | Kind.``'`` ->
            skip s |> ignore
            lexSingleQuotedString s
        | Kind.``(`` ->
            skip s |> ignore
            Punctuator Symbol.``(``
        | Kind.``)`` ->
            skip s |> ignore
            Punctuator Symbol.``)``
        | Kind.``*`` ->
            skip s |> ignore
            match peekCharOrEnd s with
            | '=' ->
                skip s |> ignore
                Punctuator Symbol.``*=``
            | '*' ->
                skip s |> ignore
                match peek s with
                | i when i = int '=' ->
                    skip s |> ignore
                    Punctuator Symbol.``**=``
                | _ ->
                    Punctuator Symbol.``**``
            | _ ->
                Punctuator Symbol.``*``
        | Kind.``+`` ->
            skip s |> ignore
            match parseKind (peek s) with
            | Kind.``+`` ->
                skip s |> ignore
                Punctuator Symbol.``++``
            | Kind.``=`` ->
                skip s |> ignore
                Punctuator Symbol.``+=``
            | _ ->
                Punctuator Symbol.``+``
        | Kind.``,`` ->
            skip s |> ignore
            Punctuator Symbol.``,``
        | Kind.``-`` ->
            skip s |> ignore
            match parseKind (peek s) with
            | Kind.``-`` ->
                skip s |> ignore
                Punctuator Symbol.``--``
            | Kind.``=`` ->
                skip s |> ignore
                Punctuator Symbol.``-=``
            | _ ->
                Punctuator Symbol.``-``
        | Kind.``.`` ->
            skip s |> ignore
            lexAfterDot s
        | Kind.``/`` ->
            skip s |> ignore
            match parseKind (peek s) with
            | Kind.``*`` ->
                skip s |> ignore
                skipMultiLineComment s
                loop ()
            | Kind.``/`` ->
                skip s |> ignore
                skipSingleLineComment s
                loop ()
            // a regular expression can start with `=` too
            | Kind.``=`` when not (isRegexAllowed s) ->
                skip s |> ignore
                Punctuator Symbol.``/=``
            | _ ->
                if isRegexAllowed s then
                    lexRegexLiteral s
                else
                    Punctuator Symbol.``/``
        | Kind.``:`` ->
            skip s |> ignore
            Punctuator Symbol.``:``
        | Kind.``;`` ->
            skip s |> ignore
            Punctuator Symbol.``;``
        | Kind.``<`` ->
            skip s |> ignore
            match peekCharOrEnd s with
            | '=' ->
                skip s |> ignore
                Punctuator Symbol.``<=``
            | '<' ->
                skip s |> ignore
                match peekCharOrEnd s with
                | '=' ->
                    skip s |> ignore
                    Punctuator Symbol.``<<=``
                | _ ->
                    Punctuator Symbol.``<<``
            | _ ->
                Punctuator Symbol.``<``
        | Kind.``=`` ->
            skip s |> ignore
            match peekCharOrEnd s with
            | '>' ->
                skip s |> ignore
                Punctuator Symbol.``=>``
            | '=' ->
                skip s |> ignore
                match peekCharOrEnd s with
                | '=' ->
                    skip s |> ignore
                    Punctuator Symbol.``===``
                | _ ->
                    Punctuator Symbol.``==``
            | _ ->
                Punctuator Symbol.``=``
        | Kind.``>`` ->
            skip s |> ignore
            match peekCharOrEnd s with
            | '=' ->
                skip s |> ignore
                Punctuator Symbol.``>=``
            | '>' ->
                skip s |> ignore
                match peekCharOrEnd s with
                | '=' ->
                    skip s |> ignore
                    Punctuator Symbol.``>>=``
                | '>' ->
                    skip s |> ignore
                    match peekCharOrEnd s with
                    | '=' ->
                        skip s |> ignore
                        Punctuator Symbol.``>>>=``
                    | _ ->
                        Punctuator Symbol.``>>>``
                | _ ->
                    Punctuator Symbol.``>>``
            | _ ->
                Punctuator Symbol.``>``
        | Kind.``?`` ->
            skip s |> ignore
            match peek s with
            | i when i = int '?' ->
                skip s |> ignore
                match peek s with
                | i when i = int '=' ->
                    skip s |> ignore
                    Punctuator Symbol.``??=``
                | _ ->
                    Punctuator Symbol.``??``
            | i when i = int '.' ->
                skip s |> ignore
                // `a?.5:b` is a conditional expression with the number .5
                match peek s with
                | i when i >= int '0' && i <= int '9' ->
                    unskip s '.'
                    Punctuator Symbol.``?``
                | _ ->
                    Punctuator Symbol.``?.``
            | _ ->
                Punctuator Symbol.``?``
        | Kind.``[`` ->
            skip s |> ignore
            Punctuator Symbol.``[``
        | Kind.``\`` ->
            skip s |> ignore
            match skipChar s with
            | 'u' ->
                readUnicodeEscapeSequence s
                lexIdentifierName false s
            | _ ->
                error s "Invalid escape sequence."
        | Kind.``]`` ->
            skip s |> ignore
            Punctuator Symbol.``]``
        | Kind.``^`` ->
            skip s |> ignore
            match peekCharOrEnd s with
            | '=' ->
                skip s |> ignore
                Punctuator Symbol.``^=``
            | _ ->
                Punctuator Symbol.``^``
        | Kind.``|`` ->
            skip s |> ignore
            match peekCharOrEnd s with
            | '|' ->
                skip s |> ignore
                match peek s with
                | i when i = int '=' ->
                    skip s |> ignore
                    Punctuator Symbol.``||=``
                | _ ->
                    Punctuator Symbol.``||``
            | '=' ->
                skip s |> ignore
                Punctuator Symbol.``|=``
            | _ ->
                Punctuator Symbol.``|``
        | Kind.``{`` ->
            skip s |> ignore
            Punctuator Symbol.``{``
        | Kind.``}`` ->
            skip s |> ignore
            Punctuator Symbol.``}``
        | Kind.``~`` ->
            skip s |> ignore
            Punctuator Symbol.``~``
        | Kind.Backtick ->
            skip s |> ignore
            lexTemplatePart s
        | _ when c = int '#' ->
            skip s |> ignore
            if parseKind (peek s) <> Kind.IdStart then error s "Expecting the name of a private member after '#'."
            read s |> ignore
            match lexIdentifierName false s with
            | Identifier n -> PrivateName n
            | t -> t
        | _ ->
            System.String.Format("Invalid character: \u{0:x4}", c)
            |> error s
    loop ()

let FromTextReader (r: System.IO.TextReader) =
    {
        buffer = System.Text.StringBuilder(512)
        reader = r
        line = 1
        column = 1
        allowRE = false
        parsedLT = false
        pushback = None
        raw = None
    }

let FromString (s: string) =
    let r = new System.IO.StringReader(s)
    FromTextReader r

let InputElementDiv s =
    s.parsedLT <- false
    s.allowRE  <- false
    let lexeme = lexToken s
    Token(lexeme, s.line, s.column, s.parsedLT) :> IToken

let TemplateContinuation s =
    s.parsedLT <- false
    let lexeme = lexTemplatePart s
    Token(lexeme, s.line, s.column, s.parsedLT) :> IToken

let InputElementRegExp s =
    s.parsedLT <- false
    s.allowRE  <- true
    let lexeme = lexToken s
    Token(lexeme, s.line, s.column, s.parsedLT) :> IToken
