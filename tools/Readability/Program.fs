module Readability

open System
open System.Collections
open System.Collections.Generic
open System.IO
open System.Text.Json
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Syntax
open FSharp.Compiler.Text
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.CSharp.Syntax
open Microsoft.FSharp.Reflection

[<Literal>]
let maximumFunctionLines = 60
[<Literal>]
let maximumLineWidth = 120

type Measurement = { File: string; Name: string; Size: int; Line: int; Kind: string }
type Allowance = { File: string; Name: string; Size: int; Count: int; Kind: string }

let private checker = FSharpChecker.Create()

let private bindingName =
    function
    | SynPat.LongIdent(longDotId = name) -> name.LongIdent |> List.map _.idText |> String.concat "."
    | SynPat.Named(ident = SynIdent(name, _)) -> name.idText
    | _ -> "<pattern>"

let private isFunction (SynBinding(headPat = pattern; expr = body)) =
    match pattern, body with
    | SynPat.LongIdent(argPats = SynArgPats.Pats(_ :: _)), _
    | _, SynExpr.Lambda _
    | _, SynExpr.MatchLambda _ -> true
    | _ -> false

let private parseFSharp file text =
    let options = { FSharpParsingOptions.Default with SourceFiles = [| file |] }
    let parsed = checker.ParseFile(file, SourceText.ofString text, options) |> Async.RunSynchronously
    let errors = parsed.Diagnostics |> Array.filter (fun problem -> string problem.Severity = "Error")
    if errors.Length > 0 then failwithf "%s: cannot measure invalid syntax: %A" file errors
    parsed.ParseTree

// This is a developer tool, not compiler runtime code. Walking syntax fields also reaches
// local and mutually recursive bindings without maintaining a second F# grammar.
let private syntaxReaders = Dictionary<Type, obj -> obj array>()
let private syntaxFields (value: obj) =
    let kind = value.GetType()
    let reader =
        match syntaxReaders.TryGetValue kind with
        | true, reader -> reader
        | _ ->
            let reader =
                if FSharpType.IsTuple kind then
                    FSharpValue.PreComputeTupleReader kind
                elif kind.Namespace = "FSharp.Compiler.Syntax" || kind.Namespace = "Microsoft.FSharp.Core" then
                    if FSharpType.IsUnion kind then
                        let tag = FSharpValue.PreComputeUnionTagReader kind
                        let cases = FSharpType.GetUnionCases kind |> Array.map FSharpValue.PreComputeUnionReader
                        fun value -> cases[tag value]value
                    elif FSharpType.IsRecord kind then
                        FSharpValue.PreComputeRecordReader kind
                    else
                        fun _ -> [||]
                else
                    fun _ -> [||]
            syntaxReaders[kind] <- reader
            reader
    reader value

let private fsharpFunctions file text =
    let found = ResizeArray<Measurement>()
    let rec visit parents (value: obj) =
        if not (isNull value) then
            let parents =
                match value with
                | :? SynBinding as binding ->
                    let (SynBinding(headPat = pattern)) = binding
                    let names = parents @ [ bindingName pattern ]
                    if isFunction binding then
                        let range = binding.RangeOfBindingWithRhs
                        found.Add {
                            File = file
                            Name = String.concat "/" names
                            Size = range.EndLine - range.StartLine + 1
                            Line = range.StartLine
                            Kind = "function"
                        }
                    names
                | _ -> parents
            match value with
            | :? string -> ()
            | :? IEnumerable as items -> items |> Seq.cast<obj> |> Seq.iter (visit parents)
            | _ -> syntaxFields value |> Array.iter (visit parents)
    visit [] (parseFSharp file text)
    List.ofSeq found

let private csharpFunctions file (text: string) =
    let tree = CSharpSyntaxTree.ParseText(text)
    let errors = tree.GetDiagnostics() |> Seq.filter (fun problem -> string problem.Severity = "Error") |> Seq.toList
    if not errors.IsEmpty then failwithf "%s: cannot measure invalid syntax: %A" file errors
    [
        for node in tree.GetRoot().DescendantNodes() do
            let name =
                match node with
                | :? BaseMethodDeclarationSyntax as method ->
                    match method with
                    | :? MethodDeclarationSyntax as method -> Some method.Identifier.Text
                    | :? ConstructorDeclarationSyntax as constructor -> Some constructor.Identifier.Text
                    | _ -> Some(string (method.Kind()))
                | :? LocalFunctionStatementSyntax as local -> Some local.Identifier.Text
                | :? AccessorDeclarationSyntax as accessor -> Some accessor.Keyword.Text
                | _ -> None
            match name with
            | None -> ()
            | Some name ->
                let owners =
                    node.Ancestors()
                    |> Seq.choose (function
                        | :? TypeDeclarationSyntax as owner -> Some owner.Identifier.Text
                        | :? MethodDeclarationSyntax as owner -> Some owner.Identifier.Text
                        | _ -> None)
                    |> Seq.rev
                    |> Seq.toList
                let span = tree.GetLineSpan node.Span
                yield {
                    File = file
                    Name = String.concat "/" (owners @ [ name ])
                    Size = span.EndLinePosition.Line - span.StartLinePosition.Line + 1
                    Line = span.StartLinePosition.Line + 1
                    Kind = "function"
                }
    ]

let private sourceFiles root =
    let excluded = set [ ".git"; ".devenv"; ".direnv"; "vendor"; "bin"; "obj"; "node_modules"; "install-test" ]
    let extensions = set [ ".fs"; ".fsx"; ".cs"; ".py"; ".sh"; ".elm" ]
    let rec walk folder = seq {
        for file in Directory.EnumerateFiles folder do
            if extensions.Contains(Path.GetExtension file) then yield file
        for child in Directory.EnumerateDirectories folder do
            if not (excluded.Contains(Path.GetFileName child)) then yield! walk child
    }
    walk root |> Seq.sort

let private measure root =
    [
        for path in sourceFiles root do
            let file = Path.GetRelativePath(root, path).Replace('\\', '/')
            let text = File.ReadAllText path
            // What is made from a grammar is not for people to edit.
            let isMade = text.Contains "{-| Made by `dotelm messages` from "
            match Path.GetExtension path with
            | ".fs"
            | ".fsx" -> yield! fsharpFunctions file text
            | ".cs" -> yield! csharpFunctions file text
            | _ -> ()
            for index, line in text.Replace("\r\n", "\n").Split('\n') |> Array.indexed do
                if line.Length > maximumLineWidth && not isMade then
                    yield { File = file; Name = line.Trim(); Size = line.Length; Line = index + 1; Kind = "line" }
    ]
    |> List.filter (fun item -> item.Kind = "line" || item.Size > maximumFunctionLines)

let private key file name kind = file, name, kind
let private allowance (item: Measurement) : Allowance = {
    File = item.File
    Name = item.Name
    Size = item.Size
    Count = 1
    Kind = item.Kind
}
let private allowances measurements =
    measurements
    |> List.map allowance
    |> List.groupBy (fun item -> key item.File item.Name item.Kind)
    |> List.map (fun (_, items) -> { List.maxBy _.Size items with Count = items.Length })
    |> List.sortBy (fun item -> key item.File item.Name item.Kind)
let private options = JsonSerializerOptions(WriteIndented = true)
let private writeAllowances path measurements =
    File.WriteAllText(path, JsonSerializer.Serialize(allowances measurements, options) + "\n")

let private violations (baseline: Allowance list) (measurements: Measurement list) =
    let budgets = baseline |> List.map (fun item -> key item.File item.Name item.Kind, item) |> Map.ofList
    measurements
    |> List.groupBy (fun item -> key item.File item.Name item.Kind)
    |> List.collect (fun (name, items) ->
        match Map.tryFind name budgets with
        | Some budget ->
            items
            |> List.mapi (fun index item -> index >= budget.Count || item.Size > budget.Size, item)
            |> List.choose (fun (failed, item) -> if failed then Some item else None)
        | None -> items)

let private selfTest () =
    let short = "let short value =\n    value\n"
    let long = "let long value =\n" + String.replicate 61 "    ignore value\n" + "    value\n"
    let functions = fsharpFunctions "test.fsx" (short + long)
    let longFunction = functions |> List.find (fun item -> item.Name = "long")
    if longFunction.Size <> 63 then failwith "Function ranges must include their header and last expression."
    if (violations [] [ longFunction ]).Length <> 1 then failwith "New long functions must fail."
    let baseline = allowances [ longFunction ]
    if not (violations baseline [ { longFunction with Size = 62 } ]).IsEmpty then failwith "Shrinking must pass."
    if (violations baseline [ { longFunction with Size = 64 } ]).IsEmpty then failwith "Growing must fail."
    let locals = fsharpFunctions "test.fsx" "let outer value =\n    let inner other = other\n    inner value\n"
    if not (locals |> List.exists (fun item -> item.Name = "outer/inner")) then failwith "Measure local functions."
    let csharp = csharpFunctions "test.cs" "class Sample { int Value() { return 1; } }"
    if csharp.Length <> 1 then failwith "Measure C# methods."
    if (violations baseline [ longFunction; longFunction ]).Length <> 1 then
        failwith "Duplicating an exception must fail."
    let line = { longFunction with Kind = "line"; Name = "overlong text"; Size = 121 }
    if (violations [] [ line ]).Length <> 1 then failwith "New long lines must fail."
    printfn "Readability gate self-tests passed."

[<EntryPoint>]
let main arguments =
    try
        match List.ofArray arguments with
        | [ "--self-test" ] ->
            selfTest ()
            0
        | [ command; root; baselinePath ] when List.contains command [ "--init"; "--check"; "--tighten" ] ->
            let measurements = measure (Path.GetFullPath root)
            let baseline =
                if File.Exists baselinePath then
                    JsonSerializer.Deserialize<Allowance list>(File.ReadAllText baselinePath)
                else
                    []
            let failures = violations baseline measurements
            if command = "--init" then
                if File.Exists baselinePath then failwith "The exception list already exists; use --tighten."
                writeAllowances baselinePath measurements
            else
                for item in failures do
                    let limit = if item.Kind = "line" then maximumLineWidth else maximumFunctionLines
                    eprintfn
                        "%s:%d: %s is %d lines/columns; split or shorten it (limit %d)."
                        item.File
                        item.Line
                        item.Name
                        item.Size
                        limit
                if failures.IsEmpty && command = "--tighten" then writeAllowances baselinePath measurements
            printfn
                "%d functions over %d lines; %d lines over %d columns."
                (measurements |> List.filter (fun item -> item.Kind = "function") |> List.length)
                maximumFunctionLines
                (measurements |> List.filter (fun item -> item.Kind = "line") |> List.length)
                maximumLineWidth
            if command = "--init" || failures.IsEmpty then 0 else 1
        | _ ->
            eprintfn "Usage: Readability (--check|--tighten|--init) ROOT EXCEPTIONS.json | --self-test"
            2
    with error ->
        eprintfn "%s" error.Message
        1
