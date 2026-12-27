/// The compiler's parser written in Elm gives what the F# one gives: trees, places, comments, errors and damage.
module DotElm.Tests.ElmParserTests

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Text
open System.Threading
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open FSharp.Reflection
open Xunit

let private parse (text: string) = InElm.call "Parsing" "parse" [ text ]

let private place (range: SourceRange) =
    let one (position: Position) = $"{position.Offset},{position.Line},{position.Column}"
    $"{one range.Start}-{one range.End}"
let private number literal =
    match literal with
    | NumericLiteral.Integer whole -> string whole
    | NumericLiteral.FloatingPoint(digits, exponent) -> $"{digits}e{exponent}"

let private group (out: StringBuilder) (name: string) write (parts: obj seq) =
    out.Append('(').Append name |> ignore
    for part in parts do
        out.Append ' ' |> ignore
        write part
    out.Append ')' |> ignore

/// Looking a type up takes far longer than reading a value of it.
let private remembered (find: 'key -> 'found) =
    let known = Dictionary<'key, 'found>()
    fun key ->
        match known.TryGetValue key with
        | true, found -> found
        | _ ->
            let found = find key
            known[key] <- found
            found

type private Shape =
    | Optional of PropertyInfo
    | Listed
    | Parts of name: string * read: (obj -> obj array)
    | Cases of tag: (obj -> int) * cases: (string * (obj -> obj array)) array

let private caseName name =
    match name with
    | "Left" -> "LeftFirst"
    | "Right" -> "RightFirst"
    | "Non" -> "NoneFirst"
    | other -> other

let private shapeOf (kind: System.Type) =
    let isMade (from: System.Type) = kind.IsGenericType && kind.GetGenericTypeDefinition() = from
    if isMade typedefof<Located<_>> then
        let value, range = kind.GetProperty "Value", kind.GetProperty "Range"
        Parts("At", (fun located -> [| range.GetValue located; value.GetValue located |]))
    elif isMade typedefof<option<_>> then
        Optional(kind.GetProperty "Value")
    elif typeof<Collections.IEnumerable>.IsAssignableFrom kind then
        Listed
    elif FSharpType.IsTuple kind then
        Parts("Operation", FSharpValue.PreComputeTupleReader kind)
    elif FSharpType.IsUnion kind then
        Cases(
            FSharpValue.PreComputeUnionTagReader kind,
            FSharpType.GetUnionCases kind
            |> Array.map (fun case -> caseName case.Name, FSharpValue.PreComputeUnionReader case)
        )
    else
        Parts((if kind.Name = "ModuleHeader" then "Header" else kind.Name), FSharpValue.PreComputeRecordReader kind)

/// A part of the F# tree as text, in the words of the Elm one.
let rec private writeOurs shape (out: StringBuilder) (value: obj) : unit =
    let write = writeOurs shape out
    match value with
    | null -> out.Append "Nothing" |> ignore
    | :? string as text -> group out "text" (string >> out.Append >> ignore) [ text ]
    | :? Rune as character -> group out "text" (string >> out.Append >> ignore) [ character ]
    | :? int as whole -> out.Append whole |> ignore
    | :? bool as isTrue -> out.Append isTrue |> ignore
    | :? NumericLiteral as literal -> out.Append(number literal) |> ignore
    | :? SourceRange as range -> out.Append(place range) |> ignore
    | _ ->
        match shape (value.GetType()) with
        | Optional found -> group out "Just" write [ found.GetValue value ]
        | Listed -> group out "list" write (Seq.cast<obj> (value :?> Collections.IEnumerable))
        | Parts(name, read) -> group out name write (read value)
        | Cases(tag, cases) ->
            let name, read = cases[tag value]
            group out name write (read value)

/// How to read a field of a compiled Elm value, when it has that field.
let private reader =
    let find =
        remembered (fun (struct (kind: System.Type, name: string)) ->
            match kind.GetProperty name, kind.GetField name with
            | null, null -> None
            | null, found -> Some found.GetValue
            | found, _ -> Some found.GetValue)
    fun (value: obj) name -> lock find (fun () -> find (struct (value.GetType(), name)))
let private field (value: obj) (name: string) =
    match reader value name with
    | Some read -> read value
    | None -> failwith $"{value.GetType()} has no {name}"
let private items (list: obj) = [
    let mutable rest = list
    while not (field rest "IsEmpty" :?> bool) do
        field rest "Head"
        rest <- field rest "Tail"
]
let private arguments (value: obj) =
    Seq.initInfinite (fun index -> reader value $"Item{index}")
    |> Seq.takeWhile Option.isSome
    |> Seq.map (fun read -> read.Value value)
    |> List.ofSeq
let private nameOf (value: obj) = value.GetType().Name.Split('`')[0]

/// A part of the Elm tree as text.
let rec private writeTheirs (out: StringBuilder) (value: obj) : unit =
    let write = writeTheirs out
    match value with
    | :? string as text -> group out "text" (string >> out.Append >> ignore) [ text ]
    | :? int64 as whole -> out.Append whole |> ignore
    | :? bool as isTrue -> out.Append isTrue |> ignore
    | _ ->
        match nameOf value, arguments value with
        | "ElmList", _ -> group out "list" write (items value)
        | "Nothing", _ -> out.Append "Nothing" |> ignore
        | "Range", [ start; line; column; finish; lastLine; lastColumn ] ->
            out.Append $"{start},{line},{column}-{finish},{lastLine},{lastColumn}" |> ignore
        | ("NumberPattern" | "NumberLiteral" as name), [ :? string as digits ] ->
            group out name (fun _ -> out.Append(number (Lexer.number digits)) |> ignore) [ digits ]
        | name, parts -> group out name write parts

let private shown write (value: obj) =
    let out = StringBuilder()
    write out value
    out.ToString()
let private joined (texts: string seq) = String.Join(",", texts)

let private shape =
    let find = remembered shapeOf
    fun kind -> lock find (fun () -> find kind)

let private ours text = [
    let report = Parser.parsePartial text
    match report.Tree with
    | None -> "no header"
    | Some tree ->
        shown (writeOurs shape) tree.Header
        $"end {tree.Range.End.Offset}"
        for part in tree.Imports do
            shown (writeOurs shape) part
        for part in tree.Declarations do
            shown (writeOurs shape) part
        for comment in tree.Comments do
            $"{place comment.Range} {comment.Value.Kind} {comment.Value.Text}"
    for error in report.Errors do
        $"error {place error.Range} {error.Expected}|{error.Found}|{error.Hint}"
    for damage in report.Damage do
        $"damage {place damage.Range} {damage.ErrorIndex} {joined damage.Values} {joined damage.Types} "
        + $"{joined damage.Operators} {damage.UnknownBindings} {damage.Imports}"
]

let private theirs text = [
    let report = parse text
    let range value = shown writeTheirs (field value "range")
    match arguments (field report "header") with
    | [ header ] ->
        shown writeTheirs header
        $"""end {arguments (field report "end") |> List.item 3}"""
        for part in items (field report "imports") do
            shown writeTheirs part
        for part in items (field report "declarations") do
            shown writeTheirs part
        for comment in items (field report "comments") do
            match arguments comment with
            | [ kind; words; start; line; column; finish; lastLine; lastColumn ] ->
                $"{start},{line},{column}-{finish},{lastLine},{lastColumn} {nameOf kind} {words}"
            | other -> failwith $"a comment of {other.Length} parts"
    | _ -> "no header"
    for error in items (field report "errors") do
        let words = field (field error "problem")
        $"""error {range error} {words "expected"}|{words "found"}|{words "hint"}"""
    for damage in items (field report "damage") do
        let names name = joined (items (field damage name) |> Seq.map string)
        $"""damage {range damage} {field damage "errorIndex"} {names "values"} {names "types"} """
        + $"""{names "operators"} {field damage "unknownBindings"} {field damage "imports"}"""
]

/// A tree can be deep, and writing it goes as deep.
let private deeply work =
    let mutable failure = None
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

let private same (name: string) text =
    let expected, actual = ours text, theirs text
    if expected <> actual then
        let first = Seq.zip expected actual |> Seq.takeWhile (fun (one, other) -> one = other) |> Seq.length
        let at (lines: string list) = List.tryItem first lines |> Option.defaultValue "nothing more"
        failwith $"{name}\n{text}\nF#:  {at expected}\nElm: {at actual}"

let private sources =
    lazy
        [|
            for folder in [ "vendor"; "src"; "packages"; "templates"; "examples"; "tests/elm" ] do
                // In an order of their own, so that the texts made at random are the same everywhere.
                yield!
                    Directory.GetFiles(Path.Combine(root, folder), "*.elm", SearchOption.AllDirectories)
                    |> Array.sortWith (fun one other -> String.CompareOrdinal(one, other))
        |]

[<Fact>]
let ``every Elm file here has the same tree`` () =
    deeply (fun () ->
        Assert.True(sources.Value.Length > 100, $"only {sources.Value.Length} files")
        for path in sources.Value do
            same path (File.ReadAllText path))

let private pieces =
    ("( ) [ ] { } , = -> | : :: . .. \\ let in case of if then else as type alias port infix left import module "
     + "exposing invariant requires ensures foreign effect where a B B.c _ 1 2.5 - + 'a' {- -} -- ' \"")
        .Split
        ' '
    |> Array.append [| "\n"; "\n    "; "\n  "; "\nx"; " -"; "- "; "\t"; "\"s\\n\\u{0041}\\\\\"" |]

/// A few lines of a file with up to four mistakes made in them.
let private broken (random: Random) (text: string) =
    let lines = text.Split '\n'
    let part = String.Join("\n", lines |> Array.skip (random.Next lines.Length) |> Array.truncate (1 + random.Next 40))
    let harm (part: string) _ =
        let position = random.Next(part.Length + 1)
        let piece = pieces[random.Next pieces.Length]
        match random.Next 4 with
        | 0 -> part.Insert(position, piece)
        | 1 -> part.Insert(position, " " + piece + " ")
        | 2 -> part.Remove(position, min (part.Length - position) (1 + random.Next 12))
        | _ -> part.Replace("\n    ", (if random.Next 2 = 0 then "\n   " else "\n"))
    List.fold harm part [ 1 .. random.Next 5 ]

[<Fact>]
let ``broken texts have the same mistakes`` () =
    deeply (fun () ->
        let random = Random 11
        let texts = sources.Value |> Array.map File.ReadAllText
        for number in 1..1500 do
            same $"broken {number}" (broken random texts[random.Next texts.Length])
            let separator = if random.Next 3 = 0 then "" else " "
            same
                $"pieces {number}"
                (String.Join(separator, [ for _ in 1 .. random.Next 14 -> pieces[random.Next pieces.Length] ])))

[<Fact>]
let ``a bar that stands too far left is the same mistake`` () =
    deeply (fun () ->
        same "in a record" "x =\n    { a\n| b = 1 }\n"
        same "in a type" "type alias X a =\n    { a\n| b : Int }\n")

[<Fact>]
let ``a broken operator is told of the same`` () =
    deeply (fun () ->
        for line in [ "infix left 9 (requires<<) = composeL"; "infix left 9 (<<"; "infix left 9 x"; "infix" ] do
            same line ("module Main exposing (..)\n" + line + "\n"))

[<Fact>]
let ``long and deep texts have the same tree or the same mistake`` () =
    let nested depth = "x = " + String.replicate depth "(" + "1" + String.replicate depth ")"
    deeply (fun () ->
        for depth in [ 60; 127; 128; 129 ] do
            same $"{depth} brackets" (nested depth)
        same "minus signs" ("x = " + String.replicate 200 "- " + "1")
        same "else if" ("x =\n    " + String.replicate 5000 "if a then b else " + "c")
        same "a long list" ("x = [" + String.replicate 5000 "1," + "1]")
        same "a long sum" ("x = a" + String.replicate 5000 " + a")
        same "many mistakes" (String.replicate 300 "x = )\n"))
