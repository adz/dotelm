/// Types that a module declares or writes down mean the same to the Elm version: shapes, constructors, errors and all.
module DotElm.Tests.ElmTypesTests

open System
open System.IO
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.Libraries
open Xunit

let private joined (separator: string) (parts: string seq) = String.Join(separator, parts)
let private spaced parts = joined " " parts
let private globalText (name: GlobalName) = $"""{name.Module.Package}:{joined "." name.Module.Name}.{name.Name}"""
let private rangeText (range: SourceRange) =
    let start, stop = range.Start, range.End
    $"{start.Offset},{start.Line},{start.Column},{stop.Offset},{stop.Line},{stop.Column}"

let rec private typeText kind =
    match kind with
    | Type.Variable id -> $"v{id}"
    | Type.Named(name, items) -> "(" + spaced (globalText name :: List.map typeText items) + ")"
    | Type.Function(argument, result) -> $"({typeText argument} -> {typeText result})"
    | Type.Unit -> "()"
    | Type.Tuple items -> "(" + joined ", " (List.map typeText items) + ")"
    | Type.Record(fields, tail) ->
        let rest =
            match tail with
            | Some id -> $"v{id}"
            | None -> "none"
        "{" + rest + joined "" [ for KeyValue(name, item) in fields -> $" {name}:{typeText item}" ] + "}"
    | Type.Poison ids -> "?" + joined "," ids

let private variableText (variable: TypeVariable) =
    let suffix = if variable.RecordOnly then "+" else ""
    $"{variable.Id}{variable.Constraint}{suffix}"
let private schemeText (scheme: Scheme) =
    $"[{scheme.Variables |> List.map variableText |> spaced}] {typeText scheme.Body}"

let private infoText (info: TypeInfo) =
    let constructor' (made: ConstructorInfo) =
        $"{made.Index}{globalText made.Name} {made.Arguments |> List.map typeText |> spaced} {schemeText made.Scheme}"
    let shape =
        match info.Shape with
        | TypeShape.Union cases -> "union " + joined " | " (List.map constructor' cases)
        | TypeShape.Alias body -> "alias " + typeText body
        | TypeShape.Opaque -> "opaque"
        | TypeShape.Intrinsic -> "intrinsic"
    $"{globalText info.Name} [{info.Parameters |> List.map variableText |> spaced}] {shape}"

let private valueText (info: ValueInfo) =
    let sort =
        match info.Kind with
        | ValueKind.Definition -> "definition"
        | ValueKind.Constructor(name, index) -> $"constructor {index} of {globalText name}"
        | ValueKind.RecordConstructor fields -> "record " + spaced fields
        | ValueKind.External view -> "external " + view
    $"{globalText info.Name} {schemeText info.Scheme} {sort}"

let private errorText (error: Diagnostic) =
    joined "|" [ error.Id; error.Code; error.Path; rangeText error.Range; error.Expected; error.Found; error.Hint ]
    + joined "" [ for item in error.Related -> $" / {item.Path} {rangeText item.Range} {item.Message}" ]

/// The same few imported types as in ShownTypes.elm.
let private imported (report: ResolveTypes.Report) mention (name: QualifiedName) =
    let text = List.last name.Value
    let found count shape =
        let core = { Module = { Package = "elm/core@1.0.5"; Name = [ text ] }; Name = text }
        mention name (OriginKey.Type core)
        let parameters = [ for id in 0 .. count - 1 -> { Id = id; Constraint = Constraint.Any; RecordOnly = false } ]
        Ok { Name = core; Parameters = parameters; Shape = shape }
    match text with
    | "Int"
    | "String"
    | "Bool"
    | "Float"
    | "Char" -> found 0 TypeShape.Intrinsic
    | "List"
    | "Maybe"
    | "Set" -> found 1 TypeShape.Opaque
    | "Dict"
    | "Result" -> found 2 TypeShape.Opaque
    | "Extended" ->
        let fields = Map.ofList [ "x", Type.Unit; "more", Type.Variable 0 ]
        found 1 (TypeShape.Alias(Type.Record(fields, Some 0)))
    | _ -> Error [ report "R001" name.Range "type in scope" $"unknown type '{text}'" [] ]

let private ours text =
    match (Parser.parsePartial text).Tree with
    | None -> ""
    | Some tree ->
        let source = { Id = { Package = "app"; Name = [ "M" ] }; Path = "src/M.elm"; Text = text }
        let errors, mentions = ResizeArray<Diagnostic>(), ResizeArray<string>()
        let report code (range: SourceRange) expected found related =
            let sameHere (error: Diagnostic) = error.Code = code && error.Range.Start.Offset = range.Start.Offset
            let index = errors |> Seq.filter sameHere |> Seq.length
            let error = Diagnostics.create code source.Path range index expected found related
            errors.Add error
            error.Id
        let mention _ key =
            match key with
            | OriginKey.Type name -> mentions.Add("mentions " + globalText name)
            | _ -> ()
        let declared = ResolveTypes.declare source tree report (imported report mention) mention
        let annotations = [
            for declaration in tree.Declarations do
                match declaration.Value with
                | TypeAnnotation(name, written) ->
                    let scheme, names, problems = declared.Annotation written
                    let names = [ for KeyValue(id, text) in names -> $"{id}={text}" ]
                    spaced ([ name.Value; ":"; schemeText scheme ] @ names @ problems)
                | _ -> ()
        ]
        joined "\n" [
            for KeyValue(_, info) in declared.Types do
                infoText info
            for KeyValue(name, (info, written)) in declared.Constructors do
                $"{name} = {valueText info} at {rangeText written.Range}"
            yield! annotations
            yield! Seq.map errorText errors
            yield! mentions
        ]

let private same text =
    let expected, actual = ours text, InElm.call "ShownTypes" "declared" [ text ] :?> string
    if expected <> actual then
        let lines = Seq.zip (expected.Split '\n') (actual.Split '\n')
        let first = lines |> Seq.tryFind (fun (one, other) -> one <> other)
        failwith $"%A{first}\nin\n{text}\nF#:\n{expected}\nElm:\n{actual}"

[<Fact>]
let ``the types of every Elm file here are the same`` () =
    for folder in [ "vendor"; "src"; "packages"; "templates"; "examples"; "tests/elm" ] do
        for path in Directory.GetFiles(Path.Combine(root, folder), "*.elm", SearchOption.AllDirectories) do
            same (File.ReadAllText path)

let private someType (random: Random) =
    let names = [| "Int"; "List"; "Maybe"; "Dict"; "Extended"; "A"; "B"; "C"; "D"; "Missing"; "Other.Thing" |]
    let variables = [| "a"; "b"; "number"; "comparableKey"; "appendable"; "compappend1" |]
    let pick (items: string array) = items[random.Next items.Length]
    let rec go depth =
        let part () = go (depth - 1)
        match (if depth = 0 then random.Next 3 else random.Next 10) with
        | 0 -> pick variables
        | 1 -> "Int"
        | 2 -> pick names
        | 3 -> "()"
        | 4 -> $"({part ()} -> {part ()})"
        | 5 -> "(" + joined ", " [ for _ in 1 .. random.Next(2, 5) -> part () ] + ")"
        | 6
        | 7 ->
            let tail = if random.Next 2 = 0 then $"{pick variables} | " else ""
            "{ "
            + tail
            + joined ", " [ for _ in 1 .. random.Next(1, 4) -> $"""{pick [| "x"; "y"; "z" |]} : {part ()}""" ]
            + " }"
        | _ -> "(" + spaced (pick names :: [ for _ in 1 .. random.Next 3 -> part () ]) + ")"
    go 3

[<Fact>]
let ``types made at random are the same, and so are their mistakes`` () =
    for seed in 1..4000 do
        let random = Random seed
        // Aliases that only name each other make long chains and cycles.
        let isPlain = random.Next 3 = 0
        let parameters () = [ "a"; "b"; "number" ] |> List.filter (fun _ -> not isPlain && random.Next 2 = 0) |> spaced
        let repeated = if random.Next 9 = 0 then " a a" else ""
        let kind () = if isPlain then "List " + [| "A"; "B"; "C"; "D" |][random.Next 4] else someType random
        same (
            joined "\n" [
                "module M exposing (..)"
                for _ in 1 .. random.Next(1, 6) do
                    let name = [| "A"; "B"; "C"; "D" |][random.Next 4]
                    if random.Next 2 = 0 then
                        $"type alias {name} {parameters ()}{repeated} = {kind ()}"
                    else
                        let cases = [
                            for _ in 1 .. random.Next(1, 4) ->
                                [| "X"; "Y"; "Z"; "A" |][random.Next 4]
                                + joined "" [ for _ in 1 .. random.Next 3 -> $" ({kind ()})" ]
                        ]
                        $"""type {name} {parameters ()}{repeated} = {joined " | " cases}"""
                for _ in 1 .. random.Next 3 do
                    $"value : {kind ()}"
                ""
            ]
        )

[<Fact>]
let ``every code of the checker has the same hint`` () =
    for KeyValue(code, hint) in Codes.hints do
        Assert.Equal(hint, InElm.call "ShownTypes" "hint" [ code ] :?> string)
