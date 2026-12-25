/// A grammar says what the messages of a protocol look like (dev-docs/message-grammar.md). This reads one. It knows
/// nothing of Elm, so that other code can be made from the same grammar.
module DotElm.Cli.MessageGrammar

open System

type Order =
    | BigEndian
    | LittleEndian

/// What a count or a fixed value is worked out from.
type Formula =
    | Number of int64
    | Named of string
    | Combined of char * Formula * Formula

type Kind =
    /// A whole number of so many bits.
    | Unsigned of bits: int
    | Signed of bits: int
    /// Another message, or a list of values with names.
    | Other of string

type Limit =
    | Is of Formula
    | Range of int64 * int64
    | OneOf of int64 list
    /// What an Elm function gives for the bytes of these fields, which stand right before it.
    | Checksum of elm: string * fields: string list

/// How many there are of a field.
type Times =
    | Once
    | Repeat of Formula
    /// As many as fit in what is left, and not more than this.
    | UntilEnd of most: int64

type Field = {
    Name: string
    Kind: Kind
    Limits: Limit list
    Times: Times
    /// The number of bytes that it fills, where something else says so.
    Size: Formula option
    Order: Order option
    Line: int
}

/// Which message follows a value of the field that a switch looks at. The last one can be for all others.
type Branch = {
    Value: int64 option
    Message: string
    /// What the message has to be given.
    Given: Formula list
    Line: int
}

type Part =
    | Field of Field
    | Switch of field: string * Branch list

type Message = {
    Name: string
    /// In a frame, the name for whichever message is inside it.
    Body: string option
    /// What it has to be given, and what each of them is.
    Inputs: (string * Kind) list
    /// The message that answers this one, and what it is given.
    Reply: (string * Formula list) option
    Parts: Part list
    Line: int
}

type Names = {
    Name: string
    Bits: int
    Values: (int64 * string) list
    /// The name for every number that is not in the list.
    Rest: string option
    Line: int
}

type Grammar = { Name: string; Order: Order option; Names: Names list; Messages: Message list }

/// What is wrong in the text of a grammar.
type Problem = { Line: int; Text: string }

exception private Wrong of Problem

let private wrong line text = raise (Wrong { Line = line; Text = text })

type private Token =
    | Word of string
    | Digits of int64
    | Sign of string

let private isLetter (sign: char) = Char.IsLetter sign || sign = '_'

let private numberOf line (text: string) =
    let isHex = text.StartsWith("0x", StringComparison.OrdinalIgnoreCase)
    let style, digits =
        if isHex then
            Globalization.NumberStyles.AllowHexSpecifier, text.Substring 2
        else
            Globalization.NumberStyles.None, text
    match Int64.TryParse(digits, style, Globalization.CultureInfo.InvariantCulture) with
    | true, number -> number
    | _ -> wrong line $"`{text}` is no number"

let private tokens line (text: string) = [
    let mutable at = 0
    let mutable isOver = false
    let reach test =
        let start = at
        while at < text.Length && test text[at] do
            at <- at + 1
        text.Substring(start, at - start)
    while not isOver && at < text.Length do
        let next = if at + 1 < text.Length then text.Substring(at, 2) else ""
        if next = "--" then
            isOver <- true
        elif Char.IsWhiteSpace text[at] then
            at <- at + 1
        elif isLetter text[at] then
            Word(reach (fun sign -> isLetter sign || Char.IsDigit sign))
        elif Char.IsDigit text[at] then
            Digits(numberOf line (reach Char.IsLetterOrDigit))
        elif next = ".." then
            at <- at + 2
            Sign next
        else
            at <- at + 1
            Sign(string text[at - 1])
]

/// The tokens of one line, taken from the left.
type private Line(number: int, given: Token list) =
    let mutable left = given

    member _.Number = number
    member _.IsOver = left.IsEmpty
    member _.Next = List.tryHead left

    member _.Fail(expected: string) : 'found =
        let found =
            match left with
            | [] -> "the end of the line"
            | Word word :: _ -> $"`{word}`"
            | Digits digits :: _ -> $"`{digits}`"
            | Sign sign :: _ -> $"`{sign}`"
        wrong number $"expected {expected}, and found {found}"

    member this.Name what =
        match left with
        | Word word :: rest ->
            left <- rest
            word
        | _ -> this.Fail what

    member this.Integer() =
        match left with
        | Digits digits :: rest ->
            left <- rest
            digits
        | Sign "-" :: Digits digits :: rest ->
            left <- rest
            -digits
        | _ -> this.Fail "a number"

    /// Whether this comes next. It is taken when it does.
    member _.Takes token =
        match left with
        | next :: rest when next = token ->
            left <- rest
            true
        | _ -> false

    member this.Needs sign = if not (this.Takes(Sign sign)) then this.Fail $"`{sign}`"

    member this.End() = if not left.IsEmpty then this.Fail "the end of the line"

    /// Things between parentheses, with commas.
    member this.Inside(one: unit -> 'item) : 'item list =
        this.Needs "("
        let first = one ()
        let more = [
            while this.Takes(Sign ",") do
                one ()
        ]
        this.Needs ")"
        first :: more

let private kindOf line (word: string) =
    let bits = if word.Length > 1 && Seq.forall Char.IsDigit (word.Substring 1) then int (word.Substring 1) else 0
    match word[0], bits with
    | 'u', (8 | 16 | 32) -> Unsigned bits
    | 's', (8 | 16 | 32) -> Signed bits
    | ('u' | 's' | 'f'), bits when bits > 0 -> wrong line $"`{word}` can't be read yet: use 8, 16 or 32 bits"
    | first, _ when Char.IsUpper first -> Other word
    | _ -> wrong line $"`{word}` is no type: expected one such as u8, s16, or the name of a message"

/// A formula, with `*` and `/` before `+` and `-`.
let rec private formula (line: Line) =
    let rec sums left =
        if line.Takes(Sign "+") then sums (Combined('+', left, product line))
        elif line.Takes(Sign "-") then sums (Combined('-', left, product line))
        else left
    sums (product line)

and private product line =
    let rec products left =
        if line.Takes(Sign "*") then products (Combined('*', left, single line))
        elif line.Takes(Sign "/") then products (Combined('/', left, single line))
        else left
    products (single line)

and private single line =
    match line.Next with
    | Some(Digits _) -> Number(line.Integer())
    | Some(Word _) -> Named(line.Name "a name")
    | _ when line.Takes(Sign "(") ->
        let inside = formula line
        line.Needs ")"
        inside
    | _ -> line.Fail "a number, a name or `(`"

let private orderOf word =
    match word with
    | "bigEndian" -> Some BigEndian
    | "littleEndian" -> Some LittleEndian
    | _ -> None

/// What stands behind `=`: a formula, or a call of an Elm function such as `Checksum.modbus(unit, body)`.
let private exact (line: Line) =
    let whole = formula line
    match whole with
    | Named name when line.Takes(Sign ".") ->
        let rec path before =
            let word = line.Name "the name of a function"
            if line.Takes(Sign ".") then path (before + "." + word) else before + "." + word
        let elm = path name
        Checksum(elm, line.Inside(fun () -> line.Name "the name of a field"))
    | _ -> Is whole

let private field (line: Line) name : Field =
    let kind = kindOf line.Number (line.Name "a type")
    let mutable made = {
        Name = name
        Kind = kind
        Limits = []
        Times = Once
        Size = None
        Order = None
        Line = line.Number
    }
    let times found =
        if made.Times <> Once then wrong line.Number "says twice how many there are"
        made <- { made with Times = found }
    let limit found = made <- { made with Limits = made.Limits @ [ found ] }
    while not line.IsOver do
        if line.Takes(Sign "=") then
            limit (exact line)
        else
            match line.Name "what limits it" with
            | "range" ->
                line.Needs "("
                let low = line.Integer()
                line.Needs ".."
                let high = line.Integer()
                line.Needs ")"
                if low > high then wrong line.Number $"{low} is more than {high}"
                limit (Range(low, high))
            | "oneOf" -> limit (OneOf(line.Inside line.Integer))
            | "repeat" ->
                line.Needs "("
                times (Repeat(formula line))
                line.Needs ")"
            | "size" ->
                line.Needs "("
                made <- { made with Size = Some(formula line) }
                line.Needs ")"
            | "untilEnd" ->
                if line.Name "`max`, as what is read must have an end" <> "max" then
                    wrong line.Number "expected `max(...)` after `untilEnd`, as what is read must have an end"
                times (UntilEnd(line.Inside line.Integer |> List.exactlyOne))
            | word ->
                match orderOf word with
                | Some order -> made <- { made with Order = Some order }
                | None -> wrong line.Number $"`{word}` is no limit that can be read yet"
    made

/// A line of the text: how far it is indented, and what is on it.
type private Row = { Indent: int; Line: Line }

let private rows (text: string) = [
    for index, line in text.Replace("\r\n", "\n").Split '\n' |> Seq.indexed do
        match tokens (index + 1) line with
        | [] -> ()
        | found -> { Indent = line.Length - line.TrimStart().Length; Line = Line(index + 1, found) }
]

/// The rows that belong to the one before them, and the rest.
let private under indent (rows: Row list) =
    let isUnder (row: Row) = row.Indent > indent
    List.takeWhile isUnder rows, List.skipWhile isUnder rows

let private branch (row: Row) : Branch =
    let line = row.Line
    let value = if line.Takes(Word "else") then None else Some(line.Integer())
    let message = line.Name "the name of a message"
    let given = if line.Next = Some(Sign "(") then line.Inside(fun () -> formula line) else []
    line.End()
    { Value = value; Message = message; Given = given; Line = line.Number }

let rec private parts (rows: Row list) =
    match rows with
    | [] -> []
    | row :: rest ->
        let line = row.Line
        let inside, rest = under row.Indent rest
        let part =
            match line.Name "the name of a field, or `switch`" with
            | "switch" ->
                let field = line.Inside(fun () -> line.Name "the name of a field") |> List.exactlyOne
                line.End()
                if inside.IsEmpty then wrong line.Number "this switch has no branches"
                Switch(field, List.map branch inside)
            | name ->
                line.Needs ":"
                let found = field line name
                match inside with
                | [] -> Field found
                | extra :: _ -> extra.Line.Fail "a field, as far to the left as the one above it"
        part :: parts rest

let private message (line: Line) inside : Message =
    let name = line.Name "the name of the message"
    let mutable inputs = []
    let mutable reply = None
    while not line.IsOver do
        match line.Name "`input` or `reply`" with
        | "input" ->
            inputs <-
                line.Inside(fun () ->
                    let name = line.Name "a name"
                    line.Needs ":"
                    name, kindOf line.Number (line.Name "a type"))
        | "reply" ->
            line.Needs "("
            let answer = line.Name "the name of a message"
            let given = if line.Next = Some(Sign "(") then line.Inside(fun () -> formula line) else []
            line.Needs ")"
            reply <- Some(answer, given)
        | word -> wrong line.Number $"expected `input` or `reply`, and found `{word}`"
    { Name = name; Body = None; Inputs = inputs; Reply = reply; Parts = parts inside; Line = line.Number }

let private frame (line: Line) inside : Message =
    let name = line.Name "the name of the frame"
    let body = line.Inside(fun () -> line.Name "a name for the message inside") |> List.exactlyOne
    line.End()
    { Name = name; Body = Some body; Inputs = []; Reply = None; Parts = parts inside; Line = line.Number }

let private names (line: Line) (inside: Row list) : Names =
    let name = line.Name "a name"
    line.Needs ":"
    let bits =
        match kindOf line.Number (line.Name "a type") with
        | Unsigned bits -> bits
        | _ -> wrong line.Number "named values are numbers without a sign, such as u8"
    line.End()
    let found = [
        for row in inside do
            let value = if row.Line.Takes(Word "else") then None else Some(row.Line.Integer())
            value, row.Line.Name "a name"
            row.Line.End()
    ]
    {
        Name = name
        Bits = bits
        Values = found |> List.choose (fun (value, name) -> value |> Option.map (fun value -> value, name))
        Rest = found |> List.tryPick (fun (value, name) -> if value.IsNone then Some name else None)
        Line = line.Number
    }

let private grammar (text: string) =
    match rows text with
    | first :: rest when first.Line.Takes(Word "grammar") ->
        let rec dotted name =
            if first.Line.Takes(Sign ".") then dotted (name + "." + first.Line.Name "the rest of the name") else name
        let name = dotted (first.Line.Name "the name of the grammar")
        let order = if first.Line.IsOver then None else orderOf (first.Line.Name "a byte order")
        first.Line.End()
        let rec declarations rows made =
            match rows with
            | [] -> made
            | row :: rest ->
                let inside, rest = under row.Indent rest
                let made =
                    match row.Line.Name "`message`, `frame` or `values`" with
                    | "message" -> { made with Messages = made.Messages @ [ message row.Line inside ] }
                    | "frame" -> { made with Messages = made.Messages @ [ frame row.Line inside ] }
                    | "values" -> { made with Grammar.Names = made.Names @ [ names row.Line inside ] }
                    | word -> wrong row.Line.Number $"expected `message`, `frame` or `values`, and found `{word}`"
                declarations rest made
        declarations rest { Name = name; Order = order; Names = []; Messages = [] }
    | first :: _ -> first.Line.Fail "`grammar` and its name"
    | [] -> wrong 1 "there is nothing in this grammar"

/// The size of a number in bits, or none for another message.
let bitsOf (grammar: Grammar) kind =
    match kind with
    | Unsigned bits
    | Signed bits -> Some bits
    | Other name -> grammar.Names |> List.tryFind (fun found -> found.Name = name) |> Option.map _.Bits

let rec namesIn formula =
    match formula with
    | Number _ -> []
    | Named name -> [ name ]
    | Combined(_, left, right) -> namesIn left @ namesIn right

let private twice (what: string) (items: (string * int) list) =
    for name, found in items |> List.groupBy fst do
        match found with
        | _ :: (_, line) :: _ -> wrong line $"there are two {what} called `{name}`"
        | _ -> ()

/// The messages that a message has in it.
let private inside (message: Message) = [
    for part in message.Parts do
        match part with
        | Field { Kind = Other name; Line = line } -> name, line
        | Field _ -> ()
        | Switch(_, branches) ->
            for branch in branches do
                branch.Message, branch.Line
]

let private checkGiven (grammar: Grammar) line name (given: Formula list) =
    match grammar.Messages |> List.tryFind (fun found -> found.Name = name) with
    | None -> wrong line $"there is no message `{name}`"
    | Some { Body = Some _ } -> wrong line $"`{name}` is a frame: a message can be in it, and not the other way round"
    | Some found when found.Inputs.Length <> given.Length ->
        wrong line $"`{name}` has to be given {found.Inputs.Length} values, and gets {given.Length}"
    | Some _ -> ()

/// Whether nothing can follow this message.
let rec private goesOn (grammar: Grammar) path name =
    match grammar.Messages |> List.tryFind (fun found -> found.Name = name) with
    | Some found when not (List.contains name path) ->
        found.Parts
        |> List.exists (function
            | Field { Size = Some _ } -> false
            | Field { Times = UntilEnd _ } -> true
            | Field { Kind = Other inner } -> goesOn grammar (name :: path) inner
            | Field _ -> false
            | Switch(_, branches) ->
                branches |> List.exists (fun branch -> goesOn grammar (name :: path) branch.Message))
    | _ -> false

let private checkFits kind line (value: int64) =
    let fits =
        match kind with
        | Unsigned bits -> value >= 0L && (bits >= 63 || value < (1L <<< bits))
        | Signed bits -> bits >= 64 || (value >= -(1L <<< (bits - 1)) && value < (1L <<< (bits - 1)))
        | Other _ -> true
    if not fits then wrong line $"{value} does not fit in this field"

/// The field that a size is worked out from, and what it has more than the size. A writer goes the other way.
let sizeFrom size =
    match size with
    | Named name -> Some(name, 0L)
    | Combined('-', Named name, Number more) -> Some(name, more)
    | Combined('+', Named name, Number less) -> Some(name, -less)
    | _ -> None

/// What is in front of a part with a size has to be single numbers, so that a writer knows where the part begins.
let private checkSize (grammar: Grammar) known (message: Message) (field: Field) size =
    let before = message.Parts |> List.takeWhile ((<>) (Field field))
    let isNumber part =
        match part with
        | Field({ Times = Once } as field) -> (bitsOf grammar field.Kind).IsSome
        | _ -> false
    match field.Kind, sizeFrom size with
    | Other _, Some(name, _) when (bitsOf grammar field.Kind).IsNone && field.Times = Once ->
        if not (List.contains name known) then wrong field.Line $"`{name}` is not known here yet"
        if List.contains name (List.map fst message.Inputs) then
            wrong field.Line $"`{name}` has to be a field of `{message.Name}`, so that it can be worked out"
        if not (List.forall isNumber before) then
            wrong field.Line "only single numbers can come before a part with a size"
    | Other _, None -> wrong field.Line "a size is a field, and at most a number more or less: `size(length - 1)`"
    | _ -> wrong field.Line "only one message can have a size"

/// The bytes of a checksum are those from its first field up to itself.
let private checkChecksum (message: Message) (field: Field) named =
    let before =
        message.Parts
        |> List.takeWhile ((<>) (Field field))
        |> List.choose (function
            | Field field -> Some field.Name
            | Switch _ -> None)
    let isRightBefore =
        List.length named <= before.Length && List.skip (before.Length - List.length named) before = named
    if named.IsEmpty || not isRightBefore then
        wrong field.Line $"`{field.Name}` has to name the fields right before it, in their order"
    match field.Kind, field.Times, field.Limits with
    | Unsigned _, Once, [ _ ] -> ()
    | _ -> wrong field.Line "a checksum is one number without a sign, and has no other limit"

let private checkField (grammar: Grammar) (body: string option) known (field: Field) =
    let isKnown formula =
        for name in namesIn formula do
            if not (List.contains name known) then wrong field.Line $"`{name}` is not known here yet"
    let bits = bitsOf grammar field.Kind
    match field.Kind with
    | Other name ->
        if bits.IsNone && body <> Some name then checkGiven grammar field.Line name []
        if not field.Limits.IsEmpty then wrong field.Line "only a number can have a limit"
        if field.Times <> Once && goesOn grammar [] name then
            wrong field.Line $"`{name}` goes on to the end, so there can be only one"
    | _ -> ()
    if (bits |> Option.exists (fun bits -> bits > 8)) && (Option.orElse grammar.Order field.Order).IsNone then
        wrong field.Line "say `bigEndian` or `littleEndian`: this number has more than one byte"
    for limit in field.Limits do
        match limit with
        | Checksum _ -> ()
        | Is(Number value) -> checkFits field.Kind field.Line value
        | Is formula -> isKnown formula
        | Range(low, high) -> [ low; high ] |> List.iter (checkFits field.Kind field.Line)
        | OneOf values -> values |> List.iter (checkFits field.Kind field.Line)
    match field.Times with
    | Repeat formula -> isKnown formula
    | _ -> ()

/// A frame has one place for a message, whose length is known.
let private checkFrame (grammar: Grammar) (message: Message) body =
    if grammar.Messages |> List.exists (fun other -> other.Name = body) then
        wrong message.Line $"`{body}` is a message already: the frame needs a name of its own for what is inside"
    let places =
        message.Parts
        |> List.filter (function
            | Field { Kind = Other name } -> name = body
            | _ -> false)
    match places with
    | [ Field { Times = Once } ] -> ()
    | _ -> wrong message.Line $"a frame has one field with the type `{body}`"

let private checkSwitch (grammar: Grammar) known (message: Message) name (branches: Branch list) =
    let line = branches.Head.Line
    match message.Parts |> List.takeWhile _.IsField |> List.tryLast with
    | Some(Field { Name = before; Kind = Unsigned _ | Signed _; Times = Once }) when before = name -> ()
    | _ -> wrong line $"the line before `switch({name})` has to be the number `{name}`"
    if message.Parts.Length > 2 then
        wrong message.Line $"`{message.Name}` can have only the number `{name}` beside its switch"
    twice "branches for" [
        for branch in branches -> (branch.Value |> Option.map string |> Option.defaultValue "else"), branch.Line
    ]
    let kind =
        message.Parts
        |> List.tryPick (function
            | Field field when field.Name = name -> Some field.Kind
            | _ -> None)
    for branch in branches do
        match kind, branch.Value with
        | Some kind, Some value -> checkFits kind branch.Line value
        | _ -> ()
        checkGiven grammar branch.Line branch.Message branch.Given
        for name in List.collect namesIn branch.Given do
            if not (List.contains name known) then wrong branch.Line $"`{name}` is not known here yet"

let private checkMessage (grammar: Grammar) (message: Message) =
    message.Body |> Option.iter (checkFrame grammar message)
    let fields = [
        for part in message.Parts do
            match part with
            | Field field -> field.Name, field.Line
            | Switch _ -> ()
    ]
    twice "fields" ([ for name, _ in message.Inputs -> name, message.Line ] @ fields)
    let mutable known = message.Inputs |> List.map fst
    let mutable isOver = false
    for part in message.Parts do
        match part with
        | Field field ->
            if isOver then wrong field.Line "nothing can follow what goes on to the end, or a switch"
            checkField grammar message.Body known field
            for limit in field.Limits do
                match limit with
                | Checksum(_, named) -> checkChecksum message field named
                | _ -> ()
            field.Size |> Option.iter (checkSize grammar known message field)
            isOver <-
                match field.Times, field.Kind with
                | _ when field.Size.IsSome -> false
                | UntilEnd _, _ -> true
                | _, Other name -> goesOn grammar [ message.Name ] name
                | _ -> false
            // Only a number that is there once can be counted with.
            match field.Times, field.Kind with
            | Once, (Unsigned _ | Signed _) -> known <- field.Name :: known
            | _ -> ()
        | Switch(name, branches) ->
            let line = branches.Head.Line
            if isOver then wrong line "nothing can follow what goes on to the end, or a switch"
            isOver <- true
            checkSwitch grammar known message name branches
    match message.Reply with
    | None -> ()
    | Some(name, given) ->
        checkGiven grammar message.Line name given
        for used in List.collect namesIn given do
            if not (List.contains used known) then wrong message.Line $"`{used}` is no number of `{message.Name}`"

/// A message in itself has no end.
let private checkEnds (grammar: Grammar) =
    let messages = dict [ for message in grammar.Messages -> message.Name, message ]
    let rec follow path (name, line) =
        if List.contains name path then wrong line $"`{name}` has itself in it, so it has no end"
        match messages.TryGetValue name with
        | true, found -> inside found |> List.iter (follow (name :: path))
        | _ -> ()
    for message in grammar.Messages do
        follow [] (message.Name, message.Line)

let private check (grammar: Grammar) =
    twice "types" [
        for message in grammar.Messages do
            message.Name, message.Line
        for names in grammar.Names do
            names.Name, names.Line
    ]
    twice "names" [
        for names in grammar.Names do
            for _, name in names.Values do
                name, names.Line
    ]
    grammar.Messages |> List.iter (checkMessage grammar)
    checkEnds grammar

/// Reads the text of a grammar, and says what is wrong with it.
let read (text: string) : Result<Grammar, Problem> =
    try
        let found = grammar text
        check found
        Ok found
    with Wrong problem ->
        Error problem
