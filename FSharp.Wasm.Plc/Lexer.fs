namespace FSharp.Wasm.Plc

open System

type TokenKind =
    | TIdent
    /// a reserved word; its text is in capitals
    | TKeyword
    | TInt
    | TReal
    /// a duration (`T#1h30m`), in milliseconds
    | TTimeLit
    | TStr
    /// an operator or a mark: `:=`, `<>`, `(`
    | TOp
    /// a direct address: `%IX0.0`
    | TAddr
    | TEof

type Token =
    { Kind: TokenKind
      /// as written; for a keyword and for an operator the text that the parser compares with
      Text: string
      Int: int64
      Real: float
      Pos: Pos }

module Lexer =

    let keywords : string list =
        [ "PROGRAM"; "END_PROGRAM"; "FUNCTION_BLOCK"; "END_FUNCTION_BLOCK"; "FUNCTION"; "END_FUNCTION"
          "VAR"; "VAR_INPUT"; "VAR_OUTPUT"; "VAR_IN_OUT"; "VAR_GLOBAL"; "VAR_TEMP"; "END_VAR"; "CONSTANT"; "RETAIN"; "PERSISTENT"
          "TYPE"; "END_TYPE"; "STRUCT"; "END_STRUCT"
          "IF"; "THEN"; "ELSIF"; "ELSE"; "END_IF"; "CASE"; "OF"; "END_CASE"
          "FOR"; "TO"; "BY"; "DO"; "END_FOR"; "WHILE"; "END_WHILE"; "REPEAT"; "UNTIL"; "END_REPEAT"
          "EXIT"; "CONTINUE"; "RETURN"
          "AND"; "OR"; "XOR"; "NOT"; "MOD"; "TRUE"; "FALSE"; "ARRAY"; "AT"
          "CONFIGURATION"; "END_CONFIGURATION"; "RESOURCE"; "END_RESOURCE"; "TASK"; "WITH" ]

    let private isKeyword (upper: string) : bool = List.contains upper keywords

    let private isLetter (c: char) : bool = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
    let private isDigit (c: char) : bool = c >= '0' && c <= '9'
    let private isHex (c: char) : bool = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
    let private hexValue (c: char) : int =
        if isDigit c then int c - int '0'
        elif c >= 'a' && c <= 'f' then int c - int 'a' + 10
        else int c - int 'A' + 10

    let private pow10 (n: int) : float =
        let mutable r = 1.0
        for _ in 1 .. n do r <- r * 10.0
        r

    /// The tokens of a text, the last of them the end of the text, and what could not be read (a character that is none, a string or a comment that does not end).
    /// A reading goes on after a mistake, so that an editor can show all of them at once.
    let tokenize (src: string) : Token[] * Diagnostic list =
        let tokens = ResizeArray<Token>()
        let problems = ResizeArray<Diagnostic>()
        let n = src.Length
        let mutable i = 0
        let mutable line = 1
        let mutable lineStart = 0
        let at () : Pos = { Line = line; Col = i - lineStart + 1 }
        let peek (k: int) : char = if i + k < n then src.[i + k] else '\000'
        let add (kind: TokenKind) (text: string) (iv: int64) (rv: float) (pos: Pos) : unit =
            tokens.Add { Kind = kind; Text = text; Int = iv; Real = rv; Pos = pos }
        let newline () : unit =
            line <- line + 1
            lineStart <- i + 1
        let fail (pos: Pos) (msg: string) : unit = problems.Add { Pos = pos; Message = msg }

        while i < n do
            let c = src.[i]
            let pos = at ()
            if c = '\n' then
                newline ()
                i <- i + 1
            elif c = ' ' || c = '\t' || c = '\r' then i <- i + 1
            // comments: (* … *) and /* … */ may nest, // runs to the end of the line
            elif c = '/' && peek 1 = '/' then
                while i < n && src.[i] <> '\n' do i <- i + 1
            elif (c = '(' && peek 1 = '*') || (c = '/' && peek 1 = '*') then
                let mutable depth = 1
                i <- i + 2
                while depth > 0 && i < n do
                    if src.[i] = '\n' then
                        newline ()
                        i <- i + 1
                    elif (src.[i] = '(' && peek 1 = '*') || (src.[i] = '/' && peek 1 = '*') then
                        depth <- depth + 1
                        i <- i + 2
                    elif (src.[i] = '*' && peek 1 = ')') || (src.[i] = '*' && peek 1 = '/') then
                        depth <- depth - 1
                        i <- i + 2
                    else i <- i + 1
                if depth > 0 then fail pos "a comment is not closed"
            elif isLetter c then
                let start = i
                while i < n && (isLetter src.[i] || isDigit src.[i]) do i <- i + 1
                let word = src.Substring(start, i - start)
                let upper = word.ToUpperInvariant()
                if (upper = "T" || upper = "TIME") && peek 0 = '#' then
                    // a duration: T#1d2h3m4s5ms, with a fraction on the last part (T#1.5s)
                    i <- i + 1
                    let negative = peek 0 = '-'
                    if negative then i <- i + 1
                    let mutable total = 0.0
                    let mutable parts = 0
                    let mutable ok = true
                    while ok && i < n && (isDigit src.[i]) do
                        let numStart = i
                        while i < n && (isDigit src.[i] || src.[i] = '_') do i <- i + 1
                        let mutable value = 0.0
                        for k in numStart .. i - 1 do
                            if src.[k] <> '_' then value <- value * 10.0 + float (int src.[k] - int '0')
                        if peek 0 = '.' && isDigit (peek 1) then
                            i <- i + 1
                            let mutable scale = 0.1
                            while i < n && isDigit src.[i] do
                                value <- value + scale * float (int src.[i] - int '0')
                                scale <- scale / 10.0
                                i <- i + 1
                        let unitStart = i
                        while i < n && isLetter src.[i] && not (isDigit src.[i]) do i <- i + 1
                        let unit = src.Substring(unitStart, i - unitStart).ToLowerInvariant()
                        let factor =
                            match unit with
                            | "d" -> 86400000.0
                            | "h" -> 3600000.0
                            | "m" -> 60000.0
                            | "s" -> 1000.0
                            | "ms" -> 1.0
                            | _ -> -1.0
                        if factor < 0.0 then
                            fail pos ("a duration has d, h, m, s and ms, not '" + unit + "'")
                            ok <- false
                        else
                            total <- total + value * factor
                            parts <- parts + 1
                    if parts = 0 && ok then fail pos "a duration has numbers with units: T#5s, T#1h30m"
                    let ms = int64 (Math.Round total)
                    add TTimeLit "T#" (if negative then -ms else ms) 0.0 pos
                elif isKeyword upper then add TKeyword upper 0L 0.0 pos
                else add TIdent word 0L 0.0 pos
            elif isDigit c then
                let start = i
                while i < n && (isDigit src.[i] || src.[i] = '_') do i <- i + 1
                let mutable intValue = 0L
                for k in start .. i - 1 do
                    if src.[k] <> '_' then intValue <- intValue * 10L + int64 (int src.[k] - int '0')
                if peek 0 = '#' && (intValue = 2L || intValue = 8L || intValue = 16L) then
                    // a number with a base: 16#FF, 2#1010, 8#17
                    i <- i + 1
                    let digitsStart = i
                    let mutable value = 0L
                    while i < n && (isHex src.[i] || src.[i] = '_') do
                        if src.[i] <> '_' then
                            let d = hexValue src.[i]
                            if int64 d >= intValue then fail (at ()) ("'" + string src.[i] + "' is not a digit of base " + string intValue)
                            value <- value * intValue + int64 d
                        i <- i + 1
                    if i = digitsStart then fail pos "a number with a base needs digits: 16#FF"
                    add TInt (src.Substring(start, i - start)) value 0.0 pos
                elif (peek 0 = '.' && isDigit (peek 1)) || ((peek 0 = 'e' || peek 0 = 'E') && (isDigit (peek 1) || ((peek 1 = '-' || peek 1 = '+') && isDigit (peek 2)))) then
                    // a real: 1.5, 1.5E-3, 2E4
                    let mutable mantissa = intValue
                    let mutable decimals = 0
                    if peek 0 = '.' then
                        i <- i + 1
                        while i < n && (isDigit src.[i] || src.[i] = '_') do
                            if src.[i] <> '_' then
                                if decimals < 17 then
                                    mantissa <- mantissa * 10L + int64 (int src.[i] - int '0')
                                    decimals <- decimals + 1
                            i <- i + 1
                    let mutable exponent = 0
                    if peek 0 = 'e' || peek 0 = 'E' then
                        i <- i + 1
                        let negative = peek 0 = '-'
                        if peek 0 = '-' || peek 0 = '+' then i <- i + 1
                        let mutable e = 0
                        while i < n && isDigit src.[i] do
                            e <- e * 10 + (int src.[i] - int '0')
                            i <- i + 1
                        exponent <- if negative then -e else e
                    let shift = exponent - decimals
                    let value = if shift >= 0 then float mantissa * pow10 shift else float mantissa / pow10 (-shift)
                    add TReal (src.Substring(start, i - start)) 0L value pos
                else add TInt (src.Substring(start, i - start)) intValue 0.0 pos
            elif c = '\'' || c = '"' then
                // a string: $' $" $$ $N $L $R $T $P are the escapes of the standard
                let quote = c
                i <- i + 1
                let sb = System.Text.StringBuilder()
                let mutable closed = false
                while not closed && i < n do
                    let d = src.[i]
                    if d = quote then
                        closed <- true
                        i <- i + 1
                    elif d = '$' && i + 1 < n then
                        let e = src.[i + 1]
                        let up = Char.ToUpperInvariant e
                        if e = '\'' || e = '"' || e = '$' then sb.Append e |> ignore
                        elif up = 'N' || up = 'L' then sb.Append '\n' |> ignore
                        elif up = 'R' then sb.Append '\r' |> ignore
                        elif up = 'T' then sb.Append '\t' |> ignore
                        elif up = 'P' then sb.Append '\012' |> ignore
                        else fail (at ()) ("'$" + string e + "' is not an escape of a string")
                        i <- i + 2
                    elif d = '\n' then
                        newline ()
                        sb.Append d |> ignore
                        i <- i + 1
                    else
                        sb.Append d |> ignore
                        i <- i + 1
                if not closed then fail pos "a string is not closed"
                add TStr (sb.ToString()) 0L 0.0 pos
            elif c = '%' then
                // %IX0.0, %QW12, %MD4: the process image and the memory
                let start = i
                i <- i + 1
                while i < n && (isLetter src.[i] || isDigit src.[i] || src.[i] = '.') do i <- i + 1
                let text = src.Substring(start, i - start).ToUpperInvariant()
                if text.Length < 3 then fail pos "a direct address is %IX0.0, %QW3, %MD10"
                add TAddr text 0L 0.0 pos
            else
                let two = if i + 1 < n then src.Substring(i, 2) else ""
                if two = ":=" || two = "=>" || two = "<=" || two = ">=" || two = "<>" || two = "**" || two = ".." then
                    add TOp two 0L 0.0 pos
                    i <- i + 2
                elif "+-*/=<>()[],;:.^&#".IndexOf c >= 0 then
                    add TOp (string c) 0L 0.0 pos
                    i <- i + 1
                else
                    fail pos ("'" + string c + "' is not a character of the language")
                    i <- i + 1
        add TEof "" 0L 0.0 (at ())
        tokens.ToArray(), List.ofSeq problems
