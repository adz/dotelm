/// The Elm module for a grammar: a type, a reader and a writer for each message. The module uses the library `Message`.
module DotElm.Cli.MessageElm

open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open System
open System.IO
open DotElm.Cli.MessageGrammar

let private small (name: string) = string (Char.ToLowerInvariant name[0]) + name.Substring 1

let private lines (indent: int) (text: string) =
    let space = String(' ', indent)
    text.Split '\n' |> Array.map (fun line -> if line = "" then line else space + line) |> String.concat "\n"

/// How a formula looks in Elm. `value` gives what stands for a name.
let rec private formula value code =
    match code with
    | Number number -> string number
    | Named name -> value name
    | Combined(sign, left, right) ->
        let sign = if sign = '/' then "//" else string sign
        $"({formula value left} {sign} {formula value right})"

let private isNamed (grammar: Grammar) kind =
    match kind with
    | Other name -> grammar.Names |> List.exists (fun found -> found.Name = name)
    | _ -> false

let private isFixed (field: Field) = field.Limits |> List.exists (fun limit -> limit.IsIs || limit.IsChecksum)

/// A count that the length of a list says already. One that is worked out from others is not such a count.
let private countOf (message: Message) name =
    let isWorkedOut =
        message.Parts
        |> List.exists (function
            | Field field -> field.Name = name && isFixed field
            | Switch _ -> false)
    message.Parts
    |> List.tryPick (function
        | _ when isWorkedOut -> None
        | Field({ Times = Repeat(Named count) } as list) when count = name -> Some list
        | _ -> None)

/// The part whose size this number says, and how much more than that size the number is.
let private sizedBy (message: Message) name =
    message.Parts
    |> List.tryPick (function
        | Field { Size = Some size } ->
            sizeFrom size |> Option.bind (fun (from, more) -> if from = name then Some more else None)
        | _ -> None)

let private sizedPart (message: Message) =
    message.Parts
    |> List.tryPick (function
        | Field({ Size = Some _ } as field) -> Some field
        | _ -> None)

/// The fields that a program sees: not those that are worked out from others.
let private shown (message: Message) = [
    for part in message.Parts do
        match part with
        | Field field when isFixed field -> ()
        | Field field when (countOf message field.Name).IsSome || (sizedBy message field.Name).IsSome -> ()
        | Field field -> field
        | _ -> ()
]

let private switchOf (message: Message) =
    message.Parts
    |> List.tryPick (function
        | Switch(name, branches) -> Some(name, branches)
        | Field _ -> None)

let private elmKind kind =
    match kind with
    | Unsigned _
    | Signed _ -> "Int"
    | Other name -> name

let private elmField (message: Message) (field: Field) =
    let kind = if message.Body = Some(elmKind field.Kind) then small message.Body.Value else elmKind field.Kind
    $"""{field.Name} : {if field.Times = Once then kind else "List " + kind}"""

let private case (message: Message) (branch: Branch) = message.Name + branch.Message

/// The number has to stay in the value where the message alone does not say which it was.
let private keepsNumber (branches: Branch list) (branch: Branch) =
    branch.Value.IsNone || (branches |> List.filter (fun other -> other.Message = branch.Message)).Length > 1

let private typeOf (message: Message) =
    match switchOf message with
    | Some(_, branches) ->
        let cases =
            branches
            |> List.distinctBy _.Message
            |> List.map (fun branch ->
                let number = if keepsNumber branches branch then "Int " else ""
                $"{case message branch} {number}{branch.Message}")
        $"""type {message.Name}{"\n"}    = {String.Join("\n    | ", cases)}"""
    | None ->
        let fields = shown message |> List.map (elmField message) |> String.concat ", "
        let body = message.Body |> Option.map (fun body -> " " + small body) |> Option.defaultValue ""
        $"type alias {message.Name}{body} =\n    {{ {fields} }}"

let private inputs (message: Message) = message.Inputs |> List.map fst

/// The type of a message, as an argument.
let private typeName (message: Message) =
    match message.Body with
    | Some body -> $"({message.Name} {small body})"
    | None -> message.Name

let private signature (message: Message) result =
    (List.replicate message.Inputs.Length "Int" @ result) |> String.concat " -> "

let private orderOf (grammar: Grammar) (field: Field) =
    match field.Order |> Option.orElse grammar.Order with
    | Some LittleEndian -> "LittleEndian"
    | _ -> "BigEndian"

let private quoted (name: string) = $"\"{name}\""

/// Whether every number has a meaning, also those that are not in the list.
let private hasRest (grammar: Grammar) name =
    grammar.Names |> List.exists (fun found -> found.Name = name && found.Rest.IsSome)

/// The checksum that begins with this field.
let private checksumFrom (message: Message) name =
    message.Parts
    |> List.tryPick (function
        | Field field ->
            field.Limits
            |> List.tryPick (function
                | Checksum(elm, (first :: _ as named)) when first = name -> Some(field, elm, named)
                | _ -> None)
        | Switch _ -> None)

let private checksumOf (field: Field) =
    field.Limits
    |> List.tryPick (function
        | Checksum(elm, named) -> Some(elm, named)
        | _ -> None)

let private bytesOf (field: Field) =
    match field.Kind with
    | Unsigned bits
    | Signed bits -> bits / 8
    | Other _ -> 0

/// A reader for one field, once.
let private readOne (grammar: Grammar) (field: Field) =
    let number (word: string) (bits: int) =
        let start = $"Message.{word} {quoted field.Name} {bits / 8} {orderOf grammar field}"
        let limits =
            field.Limits
            |> List.map (function
                | Checksum _ -> ""
                | Is code -> $" |> Message.exactly {quoted field.Name} {formula id code}"
                | Range(low, high) -> $" |> Message.range {quoted field.Name} ({low}) ({high})"
                | OneOf values -> $""" |> Message.oneOf {quoted field.Name} [ {String.Join(", ", values)} ]""")
        start + String.concat "" limits
    match field.Kind with
    | Unsigned bits -> number "unsigned" bits
    | Signed bits -> number "signed" bits
    | Other name ->
        match bitsOf grammar field.Kind with
        | Some bits when hasRest grammar name -> number "unsigned" bits + $" |> Message.map {small name}FromInt"
        | Some bits ->
            number "unsigned" bits
            + $" |> Message.choose {quoted field.Name} ({small name}FromInt >> Maybe.map Message.succeed)"
        | None -> "read" + name

let private readField (grammar: Grammar) (field: Field) =
    match field.Times with
    | Once when field.Size.IsSome ->
        $"{readOne grammar field} |> Message.sized {quoted field.Name} {formula id field.Size.Value}"
    | Once -> readOne grammar field
    | Repeat count -> $"{readOne grammar field} |> Message.repeat {quoted field.Name} {formula id count}"
    | UntilEnd most -> $"{readOne grammar field} |> Message.untilEnd {quoted field.Name} {most}"

/// Each field is read inside a function of the one before it, so that it can use all that is known.
let rec private readParts (grammar: Grammar) (message: Message) parts =
    let isUsed name =
        let usedBy part =
            match part with
            | Field field ->
                [
                    for limit in field.Limits do
                        match limit with
                        | Is code -> yield! namesIn code
                        | _ -> ()
                    match field.Times with
                    | Repeat code -> yield! namesIn code
                    | _ -> ()
                    yield! field.Size |> Option.map namesIn |> Option.defaultValue []
                ]
                |> List.contains name
            | Switch(field, branches) ->
                field = name || (branches |> List.collect _.Given |> List.collect namesIn |> List.contains name)
        List.exists usedBy parts || (shown message |> List.exists (fun field -> field.Name = name))
    match parts with
    | [] ->
        let fields = shown message |> List.map (fun field -> $"{field.Name} = {field.Name}") |> String.concat ", "
        $"Message.succeed {{ {fields} }}"
    | Field field :: Switch(name, branches) :: _ when field.Name = name ->
        let branch (branch: Branch) =
            let pattern = branch.Value |> Option.map string |> Option.defaultValue "_"
            let given = branch.Given |> List.map (fun code -> " " + formula id code) |> String.concat ""
            let case = case message branch
            let case = if keepsNumber branches branch then $"({case} {name})" else case
            $"{pattern} ->\n    Just (read{branch.Message}{given} |> Message.map {case})"
        let cases = branches |> List.map branch
        let cases = if branches |> List.exists _.Value.IsNone then cases else cases @ [ "_ ->\n    Nothing" ]
        $"{readField grammar field}\n    |> Message.choose {quoted name}\n"
        + $"        (\\{name} ->\n            case {name} of\n"
        + (cases |> List.map (lines 16) |> String.concat "\n\n")
        + "\n        )"
    | Switch _ :: _ -> invalidOp "a switch stands behind its field"
    | Field field :: rest when (checksumOf field).IsSome ->
        let elm, named = (checksumOf field).Value
        $"Message.checksum {quoted field.Name} {bytesOf field} {orderOf grammar field} {elm} {named.Head}Start\n"
        + "    |> Message.andThen\n        (\\_ ->\n"
        + lines 12 (readParts grammar message rest)
        + "\n        )"
    | Field field :: rest ->
        let argument = if isUsed field.Name then field.Name else "_"
        let read =
            $"{readField grammar field}\n    |> Message.andThen\n        (\\{argument} ->\n"
            + lines 12 (readParts grammar message rest)
            + "\n        )"
        if (checksumFrom message field.Name).IsSome then
            $"Message.position\n    |> Message.andThen\n        (\\{field.Name}Start ->\n{lines 12 read}\n        )"
        else
            read

let private reader (grammar: Grammar) (message: Message) =
    let given = inputs message |> List.map (fun name -> " " + name) |> String.concat ""
    let given = given + (message.Body |> Option.map (fun body -> " read" + body) |> Option.defaultValue "")
    let body = message.Body |> Option.map (fun body -> $"Reader {small body}") |> Option.toList
    let kind = signature message (body @ [ $"Reader {typeName message}" ])
    $"read{message.Name} : {kind}\nread{message.Name}{given} =\n{lines 4 (readParts grammar message message.Parts)}"

let private writeOne (grammar: Grammar) value (field: Field) (item: string) =
    let limits =
        field.Limits
        |> List.choose (function
            | Checksum _
            | Is _ -> None
            | Range(low, high) -> Some $"it >= {low} && it <= {high}"
            | OneOf values -> Some $"""List.member it [ {String.Join(", ", values)} ]""")
    let limits =
        match field.Kind with
        // `Other 2` would read back as the name of 2.
        | Other name when hasRest grammar name -> $"{small name}FromInt it == {item}" :: limits
        | _ -> limits
    let isRight = if limits.IsEmpty then "(always True)" else $"""(\it -> {String.Join(" && ", limits)})"""
    let number (word: string) (bits: int) (item: string) =
        $"Message.{word} {quoted field.Name} {bits / 8} {orderOf grammar field} {isRight} {item}"
    match field.Kind with
    | Unsigned bits -> number "writeUnsigned" bits item
    | Signed bits -> number "writeSigned" bits item
    | Other name ->
        match bitsOf grammar field.Kind with
        | Some bits -> number "writeUnsigned" bits $"({small name}ToInt {item})"
        | None -> $"write{name} {item}"

let private writeField (grammar: Grammar) (message: Message) value (field: Field) =
    match field.Times with
    | Once -> writeOne grammar value field (value field.Name)
    | _ ->
        let one = writeOne grammar value field "item"
        $"value.{field.Name} |> List.map (\\item -> {one}) |> Message.writeAll"

/// What stands for a name in a writer: an input, what is worked out, or a field of the record `from`.
let private valueFrom (from: string) (message: Message) =
    let rec value name =
        if List.contains name (inputs message) then
            name
        else
            let field =
                message.Parts
                |> List.pick (function
                    | Field field when field.Name = name -> Some field
                    | _ -> None)
            match
                field.Limits
                |> List.tryPick (function
                    | Is code -> Some code
                    | _ -> None),
                countOf message name
            with
            | Some code, _ -> formula value code
            | None, Some list -> $"(List.length {from}.{list.Name})"
            | None, None ->
                match sizedBy message name with
                | Some more -> $"(List.length inside + ({more}))"
                | None -> $"{from}.{name}"
    value

let private valueIn = valueFrom "value"

/// A list that is longer or shorter than something else says would not read back.
let private lengths (message: Message) value = [
    for part in message.Parts do
        match part with
        | Field field ->
            let count = $"(List.length value.{field.Name})"
            let check (test: string) = $"Message.write {quoted field.Name} ({test}) {count} []"
            match field.Times with
            | Repeat(Named name) when countOf message name = Some field -> ()
            | Repeat code -> check $"{count} == {formula value code}"
            | UntilEnd most -> check $"{count} <= {most}"
            | Once -> ()
        | Switch _ -> ()
]

/// What writes a message without a switch: its fields one after another.
let private writeFields (grammar: Grammar) (message: Message) =
    let value = valueIn message
    let one part =
        match part with
        | Field { Size = Some _ } -> "Ok inside"
        | Field field -> writeField grammar message value field
        | Switch _ -> ""
    let rec writers parts =
        match parts with
        | [] -> []
        | Field first :: rest ->
            match checksumFrom message first.Name with
            | None -> one (Field first) :: writers rest
            | Some(field, elm, named) ->
                let covered = parts |> List.take named.Length |> List.map one
                let start = $"Message.writeChecksum {quoted field.Name} {bytesOf field} {orderOf grammar field} {elm}"
                let inner = String.Join("\n    , ", covered)
                $"{start}\n    [ {inner}\n    ]" :: writers (List.skip (named.Length + 1) parts)
        | Switch _ :: rest -> writers rest
    let fields = writers message.Parts
    let all = String.Join("\n    , ", fields @ lengths message value)
    let all = $"Message.writeAll\n    [ {all}\n    ]"
    match sizedPart message with
    | None -> all
    | Some part ->
        let before =
            message.Parts
            |> List.takeWhile ((<>) (Field part))
            |> List.sumBy (function
                | Field field -> (bitsOf grammar field.Kind |> Option.defaultValue 0) / 8
                | Switch _ -> 0)
        $"{writeOne grammar value part (value part.Name)}\n    |> Message.writeAround {before}\n"
        + $"        (\\inside ->\n{lines 12 all}\n        )"

let private writer (grammar: Grammar) (message: Message) =
    let given = inputs message |> List.map (fun name -> " " + name) |> String.concat ""
    let given = given + (message.Body |> Option.map (fun body -> " write" + body) |> Option.defaultValue "")
    let part = message.Body |> Option.map (fun body -> $"({small body} -> Writer)") |> Option.toList
    let kind = signature message (part @ [ typeName message; "Writer" ])
    let start = $"write{message.Name} : {kind}\nwrite{message.Name}{given} value ="
    let body =
        match switchOf message with
        | None -> writeFields grammar message
        | Some(name, branches) ->
            let field =
                message.Parts
                |> List.pick (function
                    | Field field when field.Name = name -> Some field
                    | _ -> None)
            let numbersOf (branches: Branch list) =
                branches |> List.choose _.Value |> List.map string |> String.concat ", "
            let branch (branch: Branch) =
                let same, others = branches |> List.partition (fun other -> other.Message = branch.Message)
                let keeps = keepsNumber branches branch
                let number = if keeps then "number" else string branch.Value.Value
                let valueOf used = if used = name then number else used
                let given = branch.Given |> List.map (fun code -> " " + formula valueOf code) |> String.concat ""
                let isRight =
                    if not keeps then ""
                    elif same |> List.exists _.Value.IsNone then $"not (List.member number [ {numbersOf others} ])"
                    else $"List.member number [ {numbersOf same} ]"
                let case = case message branch + (if keeps then " number" else "")
                let writes = writeOne grammar id field number
                // Otherwise it would read back as another case.
                let function' =
                    if keeps then
                        $"Message.write {quoted field.Name} ({isRight}) number []\n        , {writes}"
                    else
                        writes
                $"{case} body ->\n    Message.writeAll\n        [ {function'}\n"
                + $"        , write{branch.Message}{given} body\n        ]"
            let cases = branches |> List.distinctBy _.Message |> List.map (branch >> lines 4)
            "case value of\n" + String.concat "\n\n" cases
    $"{start}\n{lines 4 body}"

let private reply (grammar: Grammar) (message: Message) =
    message.Reply
    |> Option.map (fun (name, given) ->
        let given = given |> List.map (fun code -> " " + formula (valueFrom "asked" message) code) |> String.concat ""
        $"{{-| Reads the reply to this message.\n-}}\nreadReplyTo{message.Name} : {message.Name} -> Reader {name}\n"
        + $"readReplyTo{message.Name} asked =\n    read{name}{given}")

let private names (found: Names) =
    let kind = found.Name
    let made = if found.Rest.IsSome then kind else "Maybe " + kind
    let cases = [
        for _, name in found.Values do
            name
        yield! found.Rest |> Option.map (fun rest -> $"{rest} Int") |> Option.toList
    ]
    let from = [
        for value, name in found.Values do
            let meaning = if found.Rest.IsSome then name else "Just " + name
            $"        {value} ->\n            {meaning}"
        match found.Rest with
        | Some rest -> $"        _ ->\n            {rest} number"
        | None -> "        _ ->\n            Nothing"
    ]
    let into = [
        for value, name in found.Values do
            $"        {name} ->\n            {value}"
        yield! found.Rest |> Option.map (fun rest -> $"        {rest} number ->\n            number") |> Option.toList
    ]
    [
        $"""type {kind}{"\n"}    = {String.Join("\n    | ", cases)}"""
        $"{small kind}FromInt : Int -> {made}\n{small kind}FromInt number =\n    case number of\n"
        + String.concat "\n\n" from
        $"{small kind}ToInt : {kind} -> Int\n{small kind}ToInt value =\n    case value of\n" + String.concat "\n\n" into
    ]

/// Names that Elm or the module itself needs.
let private taken =
    set [
        yield! [
            "if"
            "then"
            "else"
            "case"
            "of"
            "let"
            "in"
            "type"
            "module"
            "where"
            "import"
            "exposing"
            "as"
            "port"
        ]
        yield! [ "Int"; "Float"; "Bool"; "True"; "False"; "String"; "Char"; "List"; "Maybe"; "Just"; "Nothing" ]
        yield! [ "Result"; "Ok"; "Err"; "Order"; "BigEndian"; "LittleEndian"; "Reader"; "Writer"; "Never"; "Message" ]
    ]

let private takenByInputs = set [ "value"; "it"; "item"; "body"; "asked"; "number"; "always"; "inside" ]

let private refused (grammar: Grammar) =
    [
        for message in grammar.Messages do
            message.Name, message.Line, taken
            for name, _ in message.Inputs do
                name, message.Line, taken + takenByInputs
            for part in message.Parts do
                match part with
                | Field field -> field.Name, field.Line, taken
                | Switch _ -> ()
        for names in grammar.Names do
            names.Name, names.Line, taken
            for _, name in names.Values do
                name, names.Line, taken
    ]
    |> List.tryFind (fun (name, _, taken) -> taken.Contains name)
    |> Option.map (fun (name, line, _) -> {
        Line = line
        Text = $"`{name}` means something in the Elm module already: choose another name"
    })

/// The modules that checksums come from.
let private imports (grammar: Grammar) =
    let modules = [
        for message in grammar.Messages do
            for part in message.Parts do
                match part with
                | Field field ->
                    match checksumOf field with
                    | Some(elm, _) -> elm.Substring(0, elm.LastIndexOf '.')
                    | None -> ()
                | Switch _ -> ()
    ]
    [
        for name in List.distinct modules do
            $"import {name}"
        "import Message exposing (Order(..), Reader, Writer)"
    ]
    |> List.sort
    |> String.concat "\n"

let private text (source: string) (grammar: Grammar) : string =
    [
        $"module {grammar.Name} exposing (..)\n\n"
        + $"{{-| Made by `dotelm messages` from {source}. Change that file, and not this one.\n-}}\n\n"
        + imports grammar
        for message in grammar.Messages do
            typeOf message
            reader grammar message
            writer grammar message
            yield! Option.toList (reply grammar message)
        yield! grammar.Names |> List.collect names
    ]
    |> String.concat "\n\n\n"
    |> fun text -> text + "\n"

/// The text of the module. `source` is the grammar's file, for whoever opens the module.
let write (source: string) (grammar: Grammar) : Result<string, Problem> =
    match refused grammar with
    | Some problem -> Error problem
    | None -> Ok(text source grammar)

let private make check (path: string) (folder: string) : Flow<Host, string, int> = flow {
    let! text = FileSystem.readAllText path |> Flow.mapError string
    let! name, made =
        read text
        |> Result.bind (fun grammar ->
            write (Path.GetFileName path) grammar |> Result.map (fun made -> grammar.Name, made))
        |> Result.mapError (fun (problem: Problem) -> $"{path}:{problem.Line}: {problem.Text}")
    // As `dotelm format` leaves it, so that a check of the project's format finds nothing.
    let! formatted = Format.formatText None made |> Flow.mapError Never.absurd
    let made = formatted.Text
    let elm = Path.Combine(folder, name.Replace('.', '/') + ".elm")
    if check then
        let! there = FileSystem.fileExists elm |> Flow.mapError string
        let! found = if there then FileSystem.readAllText elm |> Flow.mapError string else Flow.ok ""
        if found = made then
            return 0
        else
            Say.asideLine $"{elm} is not what {path} makes: run dotelm messages {path} --out {folder}"
            return 1
    else
        do! FileSystem.createDirectory (Path.GetDirectoryName elm) |> Flow.mapError string
        do! Replacing.text elm made
        Say.line $"Wrote {elm}"
        return 0
}

/// `dotelm messages GRAMMAR --out DIR [--check]`: writes the Elm module, or with --check says whether it is current.
let run (arguments: string list) : int =
    match arguments |> List.filter ((<>) "--check") with
    | [ path; "--out"; folder ] ->
        match make (List.contains "--check" arguments) path folder |> Host.run with
        | Ok code -> code
        | Error problem ->
            Say.asideLine problem
            1
    | _ ->
        Say.asideLine "dotelm messages GRAMMAR --out DIR [--check]"
        2
