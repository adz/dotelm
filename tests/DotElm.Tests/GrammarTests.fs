/// The grammar page is tested against the parser itself and against every Elm source in the repository.
module DotElm.Tests.GrammarTests

open System
open System.Collections.Generic
open System.IO
open System.Text
open System.Threading
open System.Text.RegularExpressions
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open DotElm.Tests.GrammarTokens
open Xunit

type private Terminal =
    | Literal of string
    | TokenClass of string

type private Symbol =
    | TerminalSymbol of Terminal
    | RuleSymbol of string
    | LayoutSymbol of string

type private GrammarExpression =
    | SymbolExpression of Symbol
    | Series of GrammarExpression list
    | Choice of GrammarExpression list
    | Optional of GrammarExpression
    | ZeroOrMore of GrammarExpression
    | OneOrMore of GrammarExpression

let private keywords =
    set [
        "module"
        "port"
        "where"
        "exposing"
        "import"
        "as"
        "type"
        "if"
        "then"
        "else"
        "let"
        "in"
        "case"
        "of"
    ]

let private reservedOperators = set [ "="; ":"; "->"; "<-"; "|"; "."; ".." ]

let private primitiveClasses =
    set [
        "letter"
        "lower-letter"
        "upper-letter"
        "decimal-digit"
        "nonzero-digit"
        "hex-digit"
        "space"
        "newline"
        "carriage-return"
        "line-comment-char"
        "comment-char"
        "string-char"
        "character-char"
        "multiline-string-char"
        "text-char"
        "operator-char"
        "double-quote"
        "triple-double-quote"
        "single-quote"
    ]

let private grammarBlock () =
    let lines = File.ReadAllLines(Path.Combine(root, "docs/grammar.md"))
    let collected = ResizeArray<string>()
    let mutable inside = false
    for line in lines do
        if line.Trim() = "```ebnf" then inside <- true
        elif line.Trim() = "```" && inside then inside <- false
        elif inside then collected.Add line
    String.Join("\n", collected)

let private ruleText () =
    let blocks = ResizeArray<string * string>()
    let mutable pendingName, pendingBody = "", ""
    for line in grammarBlock().Split '\n' do
        let startsRule = line.Length > 0 && not (Char.IsWhiteSpace line[0]) && line.Contains "::="
        if startsRule then
            if pendingName <> "" then blocks.Add(pendingName, pendingBody)
            let separator = line.IndexOf "::="
            pendingName <- line.Substring(0, separator).Trim()
            pendingBody <- line.Substring(separator + 3)
        elif pendingName <> "" && line.Trim() <> "" then
            pendingBody <- pendingBody + " " + line.Trim()
    if pendingName <> "" then blocks.Add(pendingName, pendingBody)
    List.ofSeq blocks

/// A recursive descent reader for the small EBNF dialect used on the grammar page.
type private GrammarReader(text: string) =
    let mutable position = 0
    let ended () = position >= text.Length
    let peek () = if ended () then '\000' else text[position]
    let take () =
        let character = peek ()
        position <- position + 1
        character
    let spaces () =
        while not (ended ()) && Char.IsWhiteSpace(peek ()) do
            position <- position + 1
    let expect wanted =
        if peek () <> wanted then failwith $"expected '{wanted}' at {position} in {text}"
        position <- position + 1
    let readName () =
        let start = position
        while not (ended ()) && (Char.IsLetterOrDigit(peek ()) || peek () = '-') do
            position <- position + 1
        if position = start then failwith $"expected a name at {position} in {text}"
        text.Substring(start, position - start)
    let readLiteral () =
        expect '"'
        let result = StringBuilder()
        while peek () <> '"' do
            let character = take ()
            if character = '\\' then
                let following = take ()
                result.Append(if following = '\\' then '\\' else following) |> ignore
            else
                result.Append character |> ignore
        expect '"'
        result.ToString()
    member private this.ParseChoice() =
        let first = this.ParseSeries()
        let alternatives = ResizeArray([ first ])
        while peek () = '|' do
            take () |> ignore
            alternatives.Add(this.ParseSeries())
        if alternatives.Count = 1 then first else Choice(List.ofSeq alternatives)
    member private this.ParseSeries() =
        let items = ResizeArray<GrammarExpression>()
        spaces ()
        while not (ended ()) && peek () <> '|' && peek () <> ')' do
            let before = position
            items.Add(this.ParsePostfix())
            if position = before then failwith $"no progress at {position} on '{peek ()}' in {text}"
            spaces ()
        match List.ofSeq items with
        | [ one ] -> one
        | many -> Series many
    member private this.ParsePostfix() =
        let atom = this.ParseAtom()
        spaces ()
        if ended () then
            atom
        else
            match peek () with
            | '?' ->
                take () |> ignore
                Optional atom
            | '*' ->
                take () |> ignore
                ZeroOrMore atom
            | '+' ->
                take () |> ignore
                OneOrMore atom
            | _ -> atom
    member private this.ParseAtom() =
        spaces ()
        match peek () with
        | '(' ->
            take () |> ignore
            let inner = this.ParseChoice()
            spaces ()
            expect ')'
            inner
        | '"' -> SymbolExpression(TerminalSymbol(Literal(readLiteral ())))
        | '<' ->
            take () |> ignore
            let name = readName ()
            expect '>'
            SymbolExpression(TerminalSymbol(TokenClass name))
        | '@' ->
            take () |> ignore
            SymbolExpression(LayoutSymbol(readName ()))
        | '~' ->
            take () |> ignore
            SymbolExpression(LayoutSymbol "adjacent")
        | _ -> SymbolExpression(RuleSymbol(readName ()))
    member this.ParseRule() = this.ParseChoice()

let private parseRules () =
    let rules = Dictionary<string, GrammarExpression>()
    for name, body in ruleText () do
        if rules.ContainsKey name then failwith $"duplicate rule {name}"
        let reader = GrammarReader(body)
        rules[name] <- reader.ParseRule()
    rules

let private references expression =
    let found = ResizeArray<Symbol>()
    let rec walk expression =
        match expression with
        | SymbolExpression symbol -> found.Add symbol
        | Series items -> List.iter walk items
        | Choice items -> List.iter walk items
        | Optional inner -> walk inner
        | ZeroOrMore inner -> walk inner
        | OneOrMore inner -> walk inner
    walk expression
    List.ofSeq found

[<Fact>]
let ``every grammar rule is defined once spelled right and reachable from source`` () =
    let rules = parseRules ()
    let known = rules.Keys |> Set.ofSeq
    let failures = ResizeArray<string>()
    for KeyValue(name, body) in rules do
        for symbol in references body do
            match symbol with
            | RuleSymbol target when not (known.Contains target) ->
                failures.Add $"{name} refers to missing rule {target}"
            | TerminalSymbol(TokenClass target) when
                not (primitiveClasses.Contains target) && not (known.Contains target)
                ->
                failures.Add $"{name} refers to missing token class {target}"
            | _ -> ()
    let reachable = HashSet<string>()
    let pending = Stack<string>()
    pending.Push "source"
    while pending.Count > 0 do
        let name = pending.Pop()
        if reachable.Add name then
            match rules.TryGetValue name with
            | true, body ->
                for symbol in references body do
                    match symbol with
                    | RuleSymbol target -> pending.Push target
                    | TerminalSymbol(TokenClass target) when not (primitiveClasses.Contains target) ->
                        pending.Push target
                    | _ -> ()
            | false, _ -> ()
    for name in known do
        if not (reachable.Contains name) then failures.Add $"rule {name} is not reachable from source"
    Assert.Empty failures

// ---------------------------------------------------------------------------
// Token matching and layout

type private Layout = {
    Baseline: int
    BlockColumn: int option
    /// Where the steps of the innermost `do` begin, or 0.
    Steps: int
    First: bool
    ColumnOne: bool
    Adjacent: bool
}

/// The rules whose first token begins a line of a block, in the block's column.
let private blocks = set [ "let-binding"; "case-branch"; "do-step"; "do-result" ]

/// These end a part of an expression, and so cannot be read as the next step.
let private closers = set [ "then"; "else"; "of"; "in" ]

type private MatchState = { Position: int; Layout: Layout }
type private Continuation = MatchState -> bool

type private TokenStream = { Tokens: GrammarTokens.Token array; EndIndex: int }

let private scan source =
    let tokens = GrammarTokens.scan source
    { Tokens = tokens; EndIndex = tokens.Length - 1 }

let private isIntegerToken text =
    match GrammarTokens.number text with
    | Integer _ -> true
    | FloatingPoint _ -> false

let private isPiece (first: char) (last: char) (token: GrammarTokens.Token) =
    token.Kind = GrammarTokens.Kind.TextPiece && token.Text.StartsWith first && token.Text.EndsWith last

let private matchesClass name (token: GrammarTokens.Token) =
    match name with
    | "lower-name" -> token.Kind = GrammarTokens.Kind.LowerName && not (keywords.Contains token.Text)
    | "upper-name" -> token.Kind = GrammarTokens.Kind.UpperName
    | "wildcard" -> token.Kind = GrammarTokens.Kind.Wildcard
    | "number" -> token.Kind = GrammarTokens.Kind.Number
    | "integer" -> token.Kind = GrammarTokens.Kind.Number && isIntegerToken token.Text
    | "precedence-digit" ->
        token.Kind = GrammarTokens.Kind.Number && token.Text.Length = 1 && Char.IsAsciiDigit token.Text[0]
    | "string" -> token.Kind = GrammarTokens.Kind.String
    | "character" -> token.Kind = GrammarTokens.Kind.Character
    | "text-whole" -> isPiece '$' '"' token
    | "text-start" -> isPiece '$' '{' token
    | "text-middle" -> isPiece '}' '{' token
    | "text-end" -> isPiece '}' '"' token
    | "operator" -> token.Kind = GrammarTokens.Kind.Operator && not (reservedOperators.Contains token.Text)
    | other -> failwith $"unknown token class {other}"

let private matchesTerminal terminal (token: GrammarTokens.Token) =
    token.Kind <> GrammarTokens.Kind.Invalid
    && token.Kind <> GrammarTokens.Kind.End
    && (match terminal with
        | Literal text -> token.Text = text
        | TokenClass name -> matchesClass name token)

/// Whether the `let` here is for the rules. The words below it decide, as in the parser: to try every way to read its
/// definitions takes ages.
let private startsNames (tokens: GrammarTokens.Token array) position endIndex =
    position < endIndex
    && (let word = tokens[position].Range.Start
        Seq.init (endIndex - position) (fun index -> tokens[position + index])
        |> Seq.tryFind (fun token -> token.Range.Start.Line > word.Line && token.Range.Start.Column <= word.Column)
        |> Option.exists (fun token -> List.contains token.Text [ "needs"; "requires"; "ensures"; "returns"; "let" ]))

/// A recogniser generated from the EBNF rules. Layout markers and the block rules are interpreted below.
type private Recogniser(rules: Dictionary<string, GrammarExpression>) =
    let mutable tokens = Array.empty<GrammarTokens.Token>
    let mutable endIndex = 0
    let mutable steps = 0
    let clearMarkers (layout: Layout) = { layout with First = false; ColumnOne = false; Adjacent = false }

    member private this.MatchTerminal terminal state (continuation: Continuation) =
        if state.Position >= endIndex then
            false
        else
            let token = tokens[state.Position]
            steps <- steps + 1
            // A source that the grammar doesn't accept can have so many readings that trying them all never ends.
            if steps > 50_000_000 then failwith "no reading found in 50 million steps"
            if not (matchesTerminal terminal token) then
                false
            else
                let layout = state.Layout
                let columnOneOk = not layout.ColumnOne || token.Range.Start.Column = 1
                let adjacentOk =
                    not layout.Adjacent
                    || (state.Position > 0 && token.Range.Start.Offset = tokens[state.Position - 1].Range.End.Offset)
                let line = token.Range.Start.Line
                let previousLine = if state.Position > 0 then tokens[state.Position - 1].Range.End.Line else line
                let column = token.Range.Start.Column
                let continuationOk =
                    layout.First
                    || line = previousLine
                    || column > layout.Baseline
                    || (column = layout.Steps && column = layout.Baseline && closers.Contains token.Text)
                if columnOneOk && adjacentOk && continuationOk then
                    continuation { state with Position = state.Position + 1; Layout = clearMarkers layout }
                else
                    false

    member private this.MatchLayout marker state (continuation: Continuation) =
        let layout = state.Layout
        match marker with
        | "col1" -> continuation { state with Layout = { layout with First = true; ColumnOne = true } }
        | "align"
        | "align-below"
        | "align-after" ->
            let isBelow () = tokens[state.Position].Range.Start.Line > tokens[state.Position - 1].Range.End.Line
            if state.Position >= endIndex || (marker = "align-below" && not (isBelow ())) then
                false
            else
                let column = tokens[state.Position].Range.Start.Column
                let previousColumn =
                    if marker = "align-after" && state.Position > 0 then
                        tokens[state.Position - 1].Range.Start.Column
                    else
                        0
                if column <= layout.Baseline || (marker = "align-after" && column <= previousColumn) then
                    false
                else
                    continuation { state with Layout = { layout with BlockColumn = Some column } }
        | "previous-column" ->
            if state.Position = 0 then
                false
            else
                let column = tokens[state.Position - 1].Range.Start.Column
                continuation { state with Layout = { layout with Baseline = column } }
        | "adjacent" -> continuation { state with Layout = { layout with Adjacent = true } }
        | "same-line"
        | "foreign-below" ->
            if state.Position = 0 || state.Position >= endIndex then
                false
            else
                let current = tokens[state.Position].Range.Start
                let previous = tokens[state.Position - 1].Range.End
                let fits =
                    if marker = "same-line" then
                        current.Line = previous.Line
                    else
                        current.Line > previous.Line && current.Column > layout.Baseline
                fits && continuation state
        | "names-for-rules" -> startsNames tokens state.Position endIndex && continuation state
        | "no-requires-condition"
        | "no-condition-clause" ->
            let words =
                if marker = "no-requires-condition" then
                    [ "requires" ]
                else
                    [ "needs"; "requires"; "ensures"; "returns" ]
            if this.HasConditions words state then false else continuation state
        | other -> failwith $"unknown layout marker {other}"

    /// Whether conditions begin here with one of these words, and a body follows them.
    member private this.HasConditions words state =
        let beginsWith words position = position < endIndex && List.contains tokens[position].Text words
        let finishes = HashSet<int>()
        let rec collect current =
            if beginsWith [ "needs"; "requires"; "ensures"; "returns" ] current.Position then
                [ "rule-clause"; "side-clause" ]
                |> List.exists (fun clause ->
                    this.MatchRule clause current (fun after -> after.Position <> current.Position && collect after))
            else
                finishes.Add current.Position |> ignore
                true
        beginsWith words state.Position
        && (collect state |> ignore
            finishes
            |> Seq.exists (fun finish ->
                finish > state.Position
                && finish < endIndex
                && tokens[finish].Range.Start.Column > state.Layout.Baseline))

    member private this.MatchRuleBody name state (continuation: Continuation) =
        match rules.TryGetValue name with
        | true, body -> this.MatchExpression body state continuation
        | false, _ -> failwith $"missing grammar rule {name}"

    member private this.MatchRule name state (continuation: Continuation) =
        let runWith layout =
            this.MatchRuleBody name { state with Layout = layout } (fun after ->
                let consumed = after.Position > state.Position
                let outer = if consumed then clearMarkers state.Layout else state.Layout
                continuation { after with Layout = outer })
        if name = "trivia" then
            continuation state
        elif blocks.Contains name then
            match state.Layout.BlockColumn with
            | Some column ->
                if state.Position >= endIndex then
                    false
                elif tokens[state.Position].Range.Start.Column <> column then
                    false
                else
                    let steps = if name.StartsWith "do-" then column else 0
                    let child = { state.Layout with Baseline = column; BlockColumn = None; Steps = steps; First = true }
                    this.MatchRuleBody name { state with Layout = child } (fun after ->
                        continuation { after with Layout = clearMarkers state.Layout })
            | None -> runWith state.Layout
        else
            runWith state.Layout

    member private this.MatchRepeat inner state (continuation: Continuation) =
        this.MatchExpression inner state (fun after ->
            if after.Position = state.Position then false else this.MatchRepeat inner after continuation)
        || continuation state

    member private this.MatchSequence items state (continuation: Continuation) =
        let rec walk items state =
            match items with
            | [] -> continuation state
            | item :: rest -> this.MatchExpression item state (fun after -> walk rest after)
        walk items state

    member private this.MatchExpression expression state (continuation: Continuation) =
        match expression with
        | SymbolExpression symbol ->
            match symbol with
            | TerminalSymbol terminal -> this.MatchTerminal terminal state continuation
            | RuleSymbol name -> this.MatchRule name state continuation
            | LayoutSymbol marker -> this.MatchLayout marker state continuation
        | Series items -> this.MatchSequence items state continuation
        | Choice alternatives ->
            List.exists (fun alternative -> this.MatchExpression alternative state continuation) alternatives
        | Optional inner -> this.MatchExpression inner state continuation || continuation state
        | ZeroOrMore inner -> this.MatchRepeat inner state continuation
        | OneOrMore inner ->
            this.MatchExpression inner state (fun after ->
                if after.Position = state.Position then false else this.MatchRepeat inner after continuation)

    member this.Accepts (rules: Dictionary<string, GrammarExpression>) (source: string) =
        let stream = scan source
        tokens <- stream.Tokens
        endIndex <- stream.EndIndex
        let initial = {
            Position = 0
            Layout = { Baseline = 1; BlockColumn = None; Steps = 0; First = false; ColumnOne = false; Adjacent = false }
        }
        match rules.TryGetValue "source" with
        | true, body ->
            this.MatchExpression body initial (fun final ->
                final.Position = endIndex && (endIndex = 0 || tokens[endIndex].Kind = GrammarTokens.Kind.End))
        | false, _ -> failwith "missing source rule"

let private acceptsGrammar (rules: Dictionary<string, GrammarExpression>) (source: string) =
    Recogniser(rules).Accepts rules source

// ---------------------------------------------------------------------------
// Random sources made from the grammar

let private expressionCost (costs: Dictionary<string, int>) (expression: GrammarExpression) =
    let rec cost (expression: GrammarExpression) =
        match expression with
        | SymbolExpression symbol ->
            match symbol with
            | TerminalSymbol _ -> 1
            | RuleSymbol name ->
                match costs.TryGetValue name with
                | true, value -> value
                | false, _ -> 1000000
            | LayoutSymbol _ -> 0
        | Series items -> items |> List.sumBy cost
        | Choice items -> items |> List.map cost |> List.min
        | Optional _ -> 0
        | ZeroOrMore _ -> 0
        | OneOrMore inner -> cost inner
    cost expression

let private minimumCosts (rules: Dictionary<string, GrammarExpression>) =
    let costs = Dictionary<string, int>()
    for KeyValue(name, body) in rules do
        costs[name] <- expressionCost costs body
    for _ in 1 .. rules.Count + 2 do
        for KeyValue(name, body) in rules do
            let value = expressionCost costs body
            if value < costs[name] then costs[name] <- value
    costs

type private Written() =
    let text = StringBuilder()
    let mutable lineHasToken = false
    let mutable column = 1
    let mutable lastStart = 1
    let mutable any = false
    let mutable adjacent = false
    member _.Any = any
    member _.LastStart = lastStart
    member _.Column = column
    member _.SetAdjacent() = adjacent <- true
    member _.Newline(indent: int) =
        if any then
            text.Append('\n') |> ignore
            text.Append(String(' ', indent)) |> ignore
            column <- indent + 1
            lineHasToken <- false
            adjacent <- false
    member _.Emit(token: string) =
        if lineHasToken && not adjacent then
            text.Append(' ') |> ignore
            column <- column + 1
        lastStart <- column
        text.Append(token) |> ignore
        column <- column + token.Length
        lineHasToken <- true
        any <- true
        adjacent <- false
    override _.ToString() = text.ToString()

type private GenerationLayout = { Baseline: int; BlockColumn: int option }

type private Generator(random: Random, rules: Dictionary<string, GrammarExpression>, costs: Dictionary<string, int>) =
    let written = Written()
    let mutable remaining = 0
    let lowerNames = [| "a"; "b"; "c"; "x"; "y"; "f"; "g"; "item"; "value"; "name" |]
    let upperNames = [| "A"; "B"; "C"; "Foo"; "Bar"; "Maybe"; "Int"; "T" |]
    let numbers = [| "0"; "1"; "42"; "0xFF"; "3.5"; "1e2"; "0.25" |]
    let integers = [| "0"; "1"; "42"; "0xFF" |]
    let strings = [| "\"a\""; "\"\""; "\"line\\n\"" |]
    let characters = [| "'a'"; "'\\n'"; "'\\u{1F600}'" |]
    let operators = [| "+"; "-"; "*"; "=="; "<"; ">"; "&&"; "||"; "++"; "|>" |]
    let chooseArray (items: string array) = items[random.Next items.Length]
    let tokenText name =
        match name with
        | "lower-name" -> chooseArray lowerNames
        | "upper-name" -> chooseArray upperNames
        | "wildcard" -> "_"
        | "number" -> chooseArray numbers
        | "integer" -> chooseArray integers
        | "precedence-digit" -> string (random.Next 10)
        | "string" -> chooseArray strings
        | "character" -> chooseArray characters
        | "text-whole" -> "$\"a {{b}} \\n\""
        | "text-start" -> "$\"a {{ {"
        | "text-middle" -> "}, {"
        | "text-end" -> "} }}\""
        | "operator" -> chooseArray operators
        | other -> failwith $"no generator for token class {other}"
    member private this.Minimal(depth: int) = depth > 14 || remaining <= 0
    member private this.ChooseAlternative depth (alternatives: GrammarExpression list) =
        if this.Minimal depth then
            List.minBy (expressionCost costs) alternatives
        else
            alternatives[random.Next alternatives.Length]
    member private this.RepeatCount depth (minimum: int) =
        if this.Minimal depth then minimum else minimum + random.Next 3
    member private this.GenerateRule name depth layout =
        if name = "trivia" then
            layout
        elif blocks.Contains name then
            match layout.BlockColumn with
            | Some column ->
                written.Newline(column - 1)
                let child = { layout with Baseline = column; BlockColumn = None }
                this.GenerateRuleBody name (depth + 1) child |> ignore
                layout
            | None ->
                this.GenerateRuleBody name (depth + 1) layout |> ignore
                layout
        elif name = "case-expression" || name = "do-expression" then
            // An operator outside the block would otherwise continue its last branch or step.
            written.Emit "("
            this.GenerateRuleBody name (depth + 1) layout |> ignore
            written.Emit ")"
            layout
        elif
            List.contains name [
                "rule-clause"
                "names-clause"
                "needs-clause"
                "ensures-clause"
                "type-rule"
                "deriving-line"
            ]
        then
            written.Newline(layout.Baseline + 3)
            this.GenerateRuleBody name (depth + 1) layout |> ignore
            layout
        else
            this.GenerateRuleBody name (depth + 1) layout |> ignore
            layout
    member private this.GenerateRuleBody name depth layout =
        match rules.TryGetValue name with
        | true, body -> this.GenerateExpression body depth layout
        | false, _ -> failwith $"missing grammar rule {name}"
    member private this.GenerateSequence items depth layout =
        let mutable current = layout
        let mutable afterConditions = false
        for item in items do
            if afterConditions then
                written.Newline(current.Baseline + 3)
                afterConditions <- false
            current <- this.GenerateExpression item depth current
            match item with
            | SymbolExpression(RuleSymbol name) when name = "conditions" || name = "ensures-clauses" ->
                afterConditions <- true
            | ZeroOrMore(SymbolExpression(RuleSymbol("type-line" | "deriving-line"))) -> afterConditions <- true
            | _ -> ()
        current
    member private this.GenerateExpression expression depth layout =
        match expression with
        | SymbolExpression symbol ->
            match symbol with
            | TerminalSymbol term ->
                match term with
                | Literal text -> written.Emit text
                | TokenClass name -> written.Emit(tokenText name)
                remaining <- remaining - 1
                layout
            | RuleSymbol name -> this.GenerateRule name depth layout
            | LayoutSymbol marker ->
                match marker with
                | "col1" ->
                    written.Newline 0
                    layout
                | "align-below" ->
                    let column = max (layout.Baseline + 4) (written.LastStart + 4)
                    { layout with BlockColumn = Some column }
                | "align" ->
                    let column = max (layout.Baseline + 4) written.Column
                    { layout with BlockColumn = Some column }
                | "align-after" ->
                    let column = max (layout.Baseline + 4) (written.LastStart + 4)
                    { layout with BlockColumn = Some column }
                | "previous-column" -> { layout with Baseline = written.LastStart }
                | "adjacent" ->
                    written.SetAdjacent()
                    layout
                | "foreign-below" ->
                    written.Newline(layout.Baseline + 3)
                    layout
                | "same-line"
                | "names-for-rules"
                | "no-requires-condition"
                | "no-condition-clause" -> layout
                | other -> failwith $"unknown layout marker {other}"
        | Series items -> this.GenerateSequence items depth layout
        | Choice alternatives -> this.GenerateExpression (this.ChooseAlternative depth alternatives) depth layout
        | Optional inner ->
            if this.Minimal depth || random.Next 2 = 0 then layout else this.GenerateExpression inner depth layout
        | ZeroOrMore inner ->
            let count = if this.Minimal depth then 0 else random.Next 3
            let mutable current = layout
            for _ in 1..count do
                if remaining > 0 then current <- this.GenerateExpression inner depth current
            current
        | OneOrMore inner ->
            let count = this.RepeatCount depth 1
            let mutable current = layout
            for _ in 1..count do
                current <- this.GenerateExpression inner depth current
            current
    member this.GenerateSource() =
        remaining <- 25 + random.Next 45
        let initial = { Baseline = 1; BlockColumn = None }
        this.GenerateExpression (SymbolExpression(RuleSymbol "source")) 0 initial |> ignore
        written.ToString()

// ---------------------------------------------------------------------------
// Fixture sources and tests

let private wrongSources = [
    "tab", "x =\t1"
    "unexpected character", "x = @"
    "open string", "x = \"abc"
    "string newline", "x = \"abc\n"
    "text with an open value", "x = $\"a {b\""
    "text without a value in its braces", "x = $\"a {}\""
    "text with a lone closing brace", "x = $\"a } b\""
    "text with two values in one brace", "x = $\"{1, 2}\""
    "text with values in triple quotes", "x = $\"\"\"a\"\"\""
    "text with values as a pattern", "f $\"a\" = 1"
    "bad escape", "x = \"\\q\""
    "long character", "x = 'ab'"
    "empty character", "x = ''"
    "short unicode escape", "x = \"\\u{12}\""
    "leading zero", "x = 012"
    "bare hex", "x = 0x"
    "number name", "x = 1x"
    "negative pattern", "f -1 = 0"
    "float pattern", "f 1.5 = 0"
    "empty module", "module A exposing (..)\n"
    "indented declaration", " x = 1"
    "continuation at column one", "x =\n1"
    "empty exposing", "module A exposing ()\nx = 1\n"
    "trailing exposing comma", "module A exposing (x,)\nx = 1\n"
    "lower module name", "module a exposing (..)\nx = 1\n"
    "import after declaration", "x = 1\nimport A\n"
    "empty record update", "x r = { r | }"
    "empty record type extension", "type alias R a = { a | }\nx = 1\n"
    "space before field", "x = r. field"
    "space in qualifier", "x = List . map"
    "trailing list comma", "x = [1,]"
    "trailing tuple comma", "x = (1,)"
    "trailing record comma", "x = { a = 1, }"
    "missing else", "x = if True then 1"
    "single equals condition", "x = if a = b then 1 else 2"
    "record colon", "x = { a : 1 }"
    "lambda without arrow", "x = \\a a"
    "case branch without arrow", "x = case a of\n    A 1"
    "let at column one", "x = let\na = 1\nin a"
    "steps on the line of their do", "x = do a <- b\n       c"
    "steps at column one", "x = do\na <- b\nc"
    "misaligned steps", "x = do\n    a <- b\n      c <- d\n    e"
    "a name for the last step", "x = do\n    a <- b"
    "a definition as a step", "x = do\n    a = b\n    c"
    "a named step outside do", "x =\n    a <- b\n    c"
    "an arrow as an operator", "x = (<-)"
    "case branch at column one", "x = case a of\nA -> 1"
    "misaligned let bindings", "x =\n    let\n        a = 1\n      b = 2\n    in\n    a"
    "misaligned case branches", "x = case a of\n        A -> 1\n      B -> 2"
    "invariant without type", "invariant x -> x"
    "invariant after a value", "a = 1\ninvariant x -> x"
    "requires on argumentless value", "f =\n    requires 1 > 0\n    1"
    "let without rules or in", "f x =\n    let\n        a = x\n    x"
    "names in a let binding",
    "f =\n    let\n        g =\n            returns a\n            ensures a\n            1\n    in\n    g"
    "needs in let binding", "f =\n    let\n        g =\n            needs Files\n            1\n    in\n    g"
    "conditions in let binding",
    "f x =\n    let\n        g y =\n            requires y > 0\n            y\n    in\n    g x"
    "let cons pattern starting with a name", "f x =\n    let\n        a :: rest = x\n    in\n    a"
    "opaque type in ordinary module", "type Foo"
    "dangling operator", "x = 1 +"
    "dot operator", "x = (.)"
    "keyword as exposed name", "module A exposing (type)\nx = 1\n"
    "lambda without pattern", "x = \\ -> 1"
    "unclosed paren", "x = (1"
    "unclosed comment", "x = 1\n{- open"
]

let private repositorySources () =
    let folders = [
        Path.Combine(root, "vendor")
        Path.Combine(root, "packages")
        Path.Combine(root, "templates")
        Path.Combine(root, "src/DotElm.InElm/src")
        Path.Combine(root, "examples")
    ]
    [
        for folder in folders do
            for path in Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories) do
                // Copies that a build made.
                if not (path.Contains "/bin/" || path.Contains "/obj/") then yield path, File.ReadAllText path
    ]
    |> List.sortBy fst

[<Fact>]
let ``random sources made from the grammar are accepted by the parser`` () =
    let rules = parseRules ()
    let costs = minimumCosts rules
    let random = Random 1729
    let generated = [
        for index in 1..300 ->
            let text = Generator(random, rules, costs).GenerateSource()
            let header = Regex.Match(text, @"\A(?<kind>port |foreign |effect )?module\s+(?<name>[\w.]+)")
            let name = $"Random{index:D3}"
            let adjusted =
                if header.Success then
                    text.Substring(0, header.Groups["name"].Index)
                    + name
                    + text.Substring(header.Groups["name"].Index + header.Groups["name"].Length)
                else
                    $"module {name} exposing (..)\n" + text
            name, adjusted
    ]
    let sources = generated |> List.map (fun (name, text) -> source name text)
    let errors = errorsOf sources |> List.filter (fun error -> error.Code = "P001")
    let failures =
        errors
        |> List.groupBy _.Path
        |> List.map (fun (path, found) ->
            let name, text = generated |> List.find (fun (candidate, _) -> (source candidate "").Path = path)
            let details = [
                for error in found ->
                    $"{error.Range.Start.Line}:{error.Range.Start.Column}: {error.Expected}; {error.Found}"
            ]
            $"{name}:\n{text}\n" + String.concat "\n" details)
    Assert.True(failures.IsEmpty, String.Join("\n----\n", failures |> Seq.truncate 4))

/// On one thread: several are slower, because each memory cleaning reads the deep stacks of them all.
let private onLargeStack (work: unit -> unit) =
    let mutable failure: exn option = None
    let thread =
        Thread(
            (fun () ->
                try
                    work ()
                with error ->
                    failure <- Some error),
            256 * 1024 * 1024
        )
    thread.Start()
    thread.Join()
    failure |> Option.iter raise

[<Fact>]
let ``every repository Elm source is accepted by the grammar recogniser`` () =
    onLargeStack (fun () ->
        let rules = parseRules ()
        // The recogniser is in this file.
        let means = [ grammarBlock (); File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, __SOURCE_FILE__)) ]
        SeenBefore.withNew "grammar" means (repositorySources ()) snd (fun sources ->
            let failures = [
                for path, text in sources do
                    if not (acceptsGrammar rules text) then path
            ]
            Assert.True(failures.IsEmpty, String.Join("\n", failures |> Seq.truncate 40))))

[<Fact>]
let ``wrong sources are refused by both parser and grammar`` () =
    let rules = parseRules ()
    let inputs = [
        for index, (name, text) in List.indexed wrongSources ->
            let moduleName = $"Bad{index:D3}"
            $"{moduleName}", name, text, source moduleName ($"module {moduleName} exposing (..)\n" + text)
    ]
    let refused =
        errorsOf [ for _, _, _, item in inputs -> item ]
        |> List.filter (fun error -> error.Code = "P001")
        |> List.map _.Path
        |> Set.ofList
    let failures = ResizeArray<string>()
    for moduleName, name, text, item in inputs do
        let parserRefused = refused.Contains item.Path
        let grammarRefused = not (acceptsGrammar rules item.Text) && not (acceptsGrammar rules text)
        if not parserRefused then failures.Add $"{name}: parser accepted"
        if not grammarRefused then failures.Add $"{name}: grammar accepted"
    Assert.Empty failures
