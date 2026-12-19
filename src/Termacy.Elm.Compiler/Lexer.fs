namespace Termacy.Elm.Compiler

open System
open System.Text

module internal Lexer =
    [<RequireQualifiedAccess>]
    type Kind = LowerName | UpperName | Wildcard | Number | Character | String | Symbol | Operator | Invalid | End
    type Token = { Kind: Kind; Text: string; Range: SourceRange; Error: Error option }
    exception InvalidSyntax of Error

    let fail range expected found hint =
        raise (InvalidSyntax { Range = range; Expected = expected; Found = found; Hint = hint })

    let scan (source: string) =
        let tokens = ResizeArray<Token>()
        let comments = ResizeArray<Located<Comment>>()
        let mutable offset = 0
        let mutable line = 1
        let mutable column = 1
        let mutable brackets = 0
        let position () = { Offset = offset; Line = line; Column = column }
        let range start = { Start = start; End = position () }
        let at text = offset + String.length text <= source.Length && source.AsSpan(offset, String.length text).SequenceEqual(text.AsSpan())
        let advance () =
            let c = source[offset]
            offset <- offset + 1
            if c = '\n' then line <- line + 1; column <- 1
            elif not (Char.IsLowSurrogate c) then column <- column + 1
        let consume n = for _ in 1..n do advance ()
        let error start expected hint =
            let found = if offset = source.Length then "end of input" else $"'{source[offset]}'"
            fail (range start) expected found hint
        let isName c = Char.IsLetterOrDigit c || c = '_'
        let isOperator c = "+-/*=.$<>:&|^?%#!~".Contains(c: char)
        let escape () =
            let start = position ()
            advance ()
            if offset = source.Length then error start "escape character" "Complete the escape sequence."
            if "nrt\\\"'".Contains source[offset] then advance ()
            elif at "u{" then
                consume 2
                let first = offset
                while offset < source.Length && Uri.IsHexDigit source[offset] do advance ()
                let digits = offset - first
                if digits < 4 || digits > 6 || not (at "}") then error start "Unicode escape \\u{0000} through \\u{10FFFF}" "Use four to six hexadecimal digits and a closing brace."
                let value = Convert.ToInt32(source.Substring(first, digits), 16)
                if value > 0x10FFFF || (value >= 0xD800 && value <= 0xDFFF) then error start "Unicode scalar value" "Use a non-surrogate code point at most 10FFFF."
                advance ()
            else error start "valid escape" "Use a standard Elm escape such as \\n or \\u{0000}."
        while offset < source.Length do
            let start = position ()
            try
                let c = source[offset]
                if c = '\t' then error start "spaces" "Replace the tab with spaces."
                elif c = ' ' || c = '\n' || c = '\r' then advance ()
                elif at "--" then
                    while offset < source.Length && source[offset] <> '\n' do advance ()
                    comments.Add { Value = { Kind = LineComment; Text = source.Substring(start.Offset, offset - start.Offset) }; Range = range start }
                elif at "{-" then
                    let kind = if at "{-|" then DocumentationComment else BlockComment
                    consume 2
                    let mutable depth = 1
                    while offset < source.Length && depth > 0 do
                        if at "{-" then depth <- depth + 1; consume 2
                        elif at "-}" then depth <- depth - 1; consume 2
                        else advance ()
                    if depth <> 0 then error start "-}" "Close the block comment."
                    comments.Add { Value = { Kind = kind; Text = source.Substring(start.Offset, offset - start.Offset) }; Range = range start }
                else
                    let kind =
                        if Char.IsLetter c || c = '_' then
                            advance ()
                            while offset < source.Length && isName source[offset] do advance ()
                            if c = '_' then
                                if offset - start.Offset <> 1 then error start "wildcard _" "Use a lowercase letter to begin a name."
                                Kind.Wildcard
                            elif Char.IsUpper c then Kind.UpperName else Kind.LowerName
                        elif Char.IsDigit c then
                            if at "0x" then
                                consume 2
                                let first = offset
                                while offset < source.Length && Uri.IsHexDigit source[offset] do advance ()
                                if offset = first then error start "hexadecimal digit" "Add digits after 0x."
                            else
                                while offset < source.Length && Char.IsDigit source[offset] do advance ()
                                if at "." && offset + 1 < source.Length && Char.IsDigit source[offset + 1] then
                                    advance ()
                                    while offset < source.Length && Char.IsDigit source[offset] do advance ()
                                if at "e" || at "E" then
                                    advance ()
                                    if at "+" || at "-" then advance ()
                                    let first = offset
                                    while offset < source.Length && Char.IsDigit source[offset] do advance ()
                                    if offset = first then error start "exponent digits" "Add digits after the exponent."
                            if offset < source.Length && isName source[offset] then error start "end of number" "Separate the number and name with a space."
                            Kind.Number
                        elif c = '"' || c = '\'' then
                            let multiline = at "\"\"\""
                            let delimiter = if multiline then "\"\"\"" else string c
                            consume delimiter.Length
                            let mutable count = 0
                            while offset < source.Length && not (at delimiter) do
                                if not multiline && (at "\n" || at "\r") then error start delimiter "Close the literal before the newline."
                                if at "\\" then escape ()
                                else
                                    let surrogate = Char.IsHighSurrogate source[offset] && offset + 1 < source.Length && Char.IsLowSurrogate source[offset + 1]
                                    advance ()
                                    if surrogate then advance ()
                                count <- count + 1
                            if not (at delimiter) then error start delimiter "Close the literal."
                            consume delimiter.Length
                            if c = '\'' && count <> 1 then error start "one Unicode character" "Put exactly one character in single quotes."
                            if c = '\'' then Kind.Character else Kind.String
                        elif "([{)]},\\".Contains c then
                            if "([{".Contains c then
                                brackets <- brackets + 1
                                if brackets > 128 then error start "nesting at most 128 levels" "Split the expression into smaller definitions."
                            elif ")]}".Contains c then brackets <- max 0 (brackets - 1)
                            advance ()
                            Kind.Symbol
                        elif isOperator c then
                            advance ()
                            while offset < source.Length && isOperator source[offset] do advance ()
                            Kind.Operator
                        else error start "Elm token" "Remove the unexpected character."
                    tokens.Add { Kind = kind; Text = source.Substring(start.Offset, offset - start.Offset); Range = range start; Error = None }
            with InvalidSyntax error ->
                tokens.Add { Kind = Kind.Invalid; Text = ""; Range = error.Range; Error = Some error }
                while offset < source.Length && source[offset] <> '\n' do advance ()
                brackets <- 0
        let ending = position ()
        tokens.Add { Kind = Kind.End; Text = ""; Range = { Start = ending; End = ending }; Error = None }
        tokens.ToArray(), List.ofSeq comments

    let number (text: string) =
        if text.StartsWith("0x", StringComparison.Ordinal) then
            Integer (Numerics.BigInteger.Parse("0" + text.Substring(2), Globalization.NumberStyles.HexNumber))
        elif text.Contains('.') || text.Contains('e') || text.Contains('E') then
            let parts = text.ToLowerInvariant().Split('e')
            let fraction = parts[0].IndexOf('.')
            let places = if fraction < 0 then 0 else parts[0].Length - fraction - 1
            let significand = Numerics.BigInteger.Parse(parts[0].Replace(".", ""), Globalization.CultureInfo.InvariantCulture)
            let exponent = if parts.Length = 1 then 0I else Numerics.BigInteger.Parse(parts[1], Globalization.CultureInfo.InvariantCulture)
            FloatingPoint (significand, exponent - bigint places)
        else Integer (Numerics.BigInteger.Parse(text, Globalization.CultureInfo.InvariantCulture))

    let literal (text: string) =
        let width = if text.StartsWith("\"\"\"", StringComparison.Ordinal) then 3 else 1
        let result = StringBuilder()
        let mutable i = width
        while i < text.Length - width do
            if text[i] <> '\\' then result.Append(text[i]) |> ignore; i <- i + 1
            else
                i <- i + 1
                if text[i] = 'u' then
                    let close = text.IndexOf('}', i + 2)
                    let value = Convert.ToInt32(text.Substring(i + 2, close - i - 2), 16)
                    result.Append(Char.ConvertFromUtf32 value) |> ignore
                    i <- close + 1
                else
                    let c = match text[i] with 'n' -> '\n' | 'r' -> '\r' | 't' -> '\t' | c -> c
                    result.Append(c) |> ignore
                    i <- i + 1
        result.ToString()
