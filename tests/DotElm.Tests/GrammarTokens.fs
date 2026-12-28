/// A tokenizer of the grammar page's terminal classes, used only by the grammar tests.
module DotElm.Tests.GrammarTokens

open System
open System.Text
open DotElm.Cli.Sources

[<RequireQualifiedAccess>]
type Kind =
    | LowerName
    | UpperName
    | Wildcard
    | Number
    | Character
    | String
    | TextPiece
    | Symbol
    | Operator
    | Invalid
    | End

type Token = { Kind: Kind; Text: string; Range: SourceRange }

type Number =
    | Integer of bigint
    | FloatingPoint of bigint * bigint

exception private BadToken

type private Scanning = {
    Source: string
    Tokens: ResizeArray<Token>
    mutable Offset: int
    mutable Line: int
    mutable Column: int
    mutable Brackets: int
    /// How many brackets were open at each place where a text stopped for a value.
    mutable Holes: int list
}

let private position scanning = { Offset = scanning.Offset; Line = scanning.Line; Column = scanning.Column }

let private rangeFrom scanning start = { Start = start; End = position scanning }

let private at scanning (text: string) =
    scanning.Offset + String.length text <= scanning.Source.Length
    && scanning.Source.AsSpan(scanning.Offset, String.length text).SequenceEqual(text.AsSpan())

let private advance scanning =
    let character = scanning.Source[scanning.Offset]
    scanning.Offset <- scanning.Offset + 1
    if character = '\n' then
        scanning.Line <- scanning.Line + 1
        scanning.Column <- 1
    elif
        not (
            Char.IsLowSurrogate character
            && scanning.Offset > 1
            && Char.IsHighSurrogate scanning.Source[scanning.Offset - 2]
        )
    then
        scanning.Column <- scanning.Column + 1

let private consume scanning count =
    for _ in 1..count do
        advance scanning

let private scalarAt scanning index =
    let mutable value = Rune.ReplacementChar
    if index < scanning.Source.Length && Rune.TryGetRuneAt(scanning.Source, index, &value) then
        ValueSome value
    else
        ValueNone

let private scalar scanning =
    match scalarAt scanning scanning.Offset with
    | ValueSome value -> value
    | ValueNone -> Rune.ReplacementChar

let private advanceScalar scanning = consume scanning (scalar scanning).Utf16SequenceLength

let private isDigit character = character >= '0' && character <= '9'

let private isUpper value =
    Rune.IsUpper value || Rune.GetUnicodeCategory value = Globalization.UnicodeCategory.TitlecaseLetter

let private isNameAt scanning index =
    scanning.Source[index] = '_'
    || isDigit scanning.Source[index]
    || (scalarAt scanning index |> ValueOption.exists Rune.IsLetter)

let private isOperator character = "+-/*=.$<>:&|^?%#!~".Contains(character: char)

let private escape scanning =
    advance scanning
    if scanning.Offset = scanning.Source.Length then
        ()
    elif "nrt\\\"'".Contains scanning.Source[scanning.Offset] then
        advance scanning
    elif at scanning "u{" then
        consume scanning 2
        let first = scanning.Offset
        while scanning.Offset < scanning.Source.Length && Uri.IsHexDigit scanning.Source[scanning.Offset] do
            advance scanning
        let digits = scanning.Offset - first
        if digits < 4 || digits > 6 || not (at scanning "}") then raise BadToken
        advance scanning
    else
        raise BadToken

let private scanNumber (scanning: Scanning) (start: Position) (character: char) =
    if at scanning "0x" then
        consume scanning 2
        let first = scanning.Offset
        while scanning.Offset < scanning.Source.Length && Uri.IsHexDigit scanning.Source[scanning.Offset] do
            advance scanning
        if scanning.Offset = first then raise BadToken
    else
        while scanning.Offset < scanning.Source.Length && isDigit scanning.Source[scanning.Offset] do
            advance scanning
        if character = '0' && scanning.Offset - start.Offset > 1 then raise BadToken
        if
            at scanning "."
            && scanning.Offset + 1 < scanning.Source.Length
            && (scalarAt scanning (scanning.Offset + 1) |> ValueOption.exists Rune.IsDigit)
        then
            advance scanning
            while scanning.Offset < scanning.Source.Length && isDigit scanning.Source[scanning.Offset] do
                advance scanning
        if at scanning "e" || at scanning "E" then
            advance scanning
            if at scanning "+" || at scanning "-" then advance scanning
            let first = scanning.Offset
            while scanning.Offset < scanning.Source.Length && isDigit scanning.Source[scanning.Offset] do
                advance scanning
            if scanning.Offset = first then raise BadToken
    if
        scanning.Offset < scanning.Source.Length
        && (isNameAt scanning scanning.Offset || (scalarAt scanning scanning.Offset |> ValueOption.exists Rune.IsNumber))
    then
        raise BadToken
    Kind.Number

let private scanName scanning character initial =
    advanceScalar scanning
    while scanning.Offset < scanning.Source.Length && isNameAt scanning scanning.Offset do
        advanceScalar scanning
    if character = '_' then Kind.Wildcard
    elif isUpper initial then Kind.UpperName
    else Kind.LowerName

let private scanLiteral (scanning: Scanning) (start: Position) (character: char) =
    let multiline = at scanning "\"\"\""
    let delimiter = if multiline then "\"\"\"" else string character
    consume scanning delimiter.Length
    let mutable count = 0
    while scanning.Offset < scanning.Source.Length && not (at scanning delimiter) do
        if not multiline && (at scanning "\n" || at scanning "\r") then raise BadToken
        if at scanning "\\" then escape scanning else advanceScalar scanning
        count <- count + 1
    if not (at scanning delimiter) then raise BadToken
    consume scanning delimiter.Length
    if character = '\'' && count <> 1 then raise BadToken
    if character = '\'' then Kind.Character else Kind.String

/// A piece of a text with values: up to the brace of the next value, or to the quote at its end.
let private scanPiece (scanning: Scanning) =
    if at scanning "$\"\"\"" then raise BadToken
    if at scanning "}" then
        scanning.Holes <- List.tail scanning.Holes
        advance scanning
    else
        consume scanning 2
    let isDoubled () = at scanning "{{" || at scanning "}}"
    while isDoubled () || not (at scanning "{" || at scanning "\"") do
        if scanning.Offset = scanning.Source.Length || at scanning "\n" || at scanning "\r" then raise BadToken
        if isDoubled () then consume scanning 2
        elif at scanning "}" then raise BadToken
        elif at scanning "\\" then escape scanning
        else advanceScalar scanning
    if at scanning "{" then scanning.Holes <- scanning.Brackets :: scanning.Holes
    advance scanning
    Kind.TextPiece

let private skipLineComment scanning =
    while scanning.Offset < scanning.Source.Length && scanning.Source[scanning.Offset] <> '\n' do
        advance scanning

let private skipBlockComment scanning =
    consume scanning 2
    let mutable depth = 1
    while scanning.Offset < scanning.Source.Length && depth > 0 do
        if at scanning "{-" then
            depth <- depth + 1
            consume scanning 2
        elif at scanning "-}" then
            depth <- depth - 1
            consume scanning 2
        else
            advance scanning
    if depth > 0 then raise BadToken

let private scanSymbol (scanning: Scanning) (character: char) =
    if "([{".Contains character then
        scanning.Brackets <- scanning.Brackets + 1
        if scanning.Brackets > 128 then raise BadToken
    elif ")]}".Contains character then
        scanning.Brackets <- max 0 (scanning.Brackets - 1)
    advance scanning
    Kind.Symbol

let private scanOne scanning =
    let start = position scanning
    let character = scanning.Source[scanning.Offset]
    if character = '\t' then
        raise BadToken
    elif character = ' ' || character = '\n' || character = '\r' then
        advance scanning
    elif at scanning "--" then
        skipLineComment scanning
    elif at scanning "{-" then
        skipBlockComment scanning
    else
        let initial = scalar scanning
        let kind =
            if Rune.IsLower initial || isUpper initial || character = '_' then
                scanName scanning character initial
            elif isDigit character then
                scanNumber scanning start character
            elif character = '"' || character = '\'' then
                scanLiteral scanning start character
            elif at scanning "$\"" || character = '}' && List.tryHead scanning.Holes = Some scanning.Brackets then
                scanPiece scanning
            elif "([{)]},\\".Contains character then
                scanSymbol scanning character
            elif isOperator character then
                advance scanning
                while scanning.Offset < scanning.Source.Length && isOperator scanning.Source[scanning.Offset] do
                    advance scanning
                Kind.Operator
            else
                raise BadToken
        scanning.Tokens.Add {
            Kind = kind
            Text = scanning.Source.Substring(start.Offset, scanning.Offset - start.Offset)
            Range = rangeFrom scanning start
        }

let private recover scanning start =
    while scanning.Offset < scanning.Source.Length && scanning.Source[scanning.Offset] <> '\n' do
        advance scanning
    scanning.Tokens.Add { Kind = Kind.Invalid; Text = ""; Range = rangeFrom scanning start }
    scanning.Brackets <- 0
    scanning.Holes <- []

let scan (source: string) : Token array =
    let source = if isNull source then "" else source
    let scanning = {
        Source = source
        Tokens = ResizeArray<Token>()
        Offset = 0
        Line = 1
        Column = 1
        Brackets = 0
        Holes = []
    }
    while scanning.Offset < scanning.Source.Length do
        let start = position scanning
        try
            scanOne scanning
        with BadToken ->
            recover scanning start
    let ending = position scanning
    scanning.Tokens.Add { Kind = Kind.End; Text = ""; Range = { Start = ending; End = ending } }
    scanning.Tokens.ToArray()

let number (text: string) : Number =
    if text.StartsWith("0x", StringComparison.Ordinal) then
        Integer(Numerics.BigInteger.Parse("0" + text.Substring(2), Globalization.NumberStyles.HexNumber))
    elif text.Contains('.') || text.Contains('e') || text.Contains('E') then
        let parts = text.ToLowerInvariant().Split('e')
        let fraction = parts[0].IndexOf('.')
        let places = if fraction < 0 then 0 else parts[0].Length - fraction - 1
        let significand =
            Numerics.BigInteger.Parse(parts[0].Replace(".", ""), Globalization.CultureInfo.InvariantCulture)
        let exponent =
            if parts.Length = 1 then
                0I
            else
                Numerics.BigInteger.Parse(parts[1], Globalization.CultureInfo.InvariantCulture)
        FloatingPoint(significand, exponent - bigint places)
    else
        Integer(Numerics.BigInteger.Parse(text, Globalization.CultureInfo.InvariantCulture))
