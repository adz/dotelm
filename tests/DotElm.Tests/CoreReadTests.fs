/// The prover works on core. The compiler in Elm hands over the same as the one in F# makes.
module DotElm.Tests.CoreReadTests

open System
open System.IO
open System.Security.Cryptography
open System.Text
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Tests.Libraries
open Xunit

let private catalogOf withTests =
    Catalogs.loadWith Project.libraries Libraries.official
    |> Host.run
    |> Result.bind (if withTests then Project.withTests else Ok)
    |> Result.defaultWith (Diagnostics.text >> failwith)

let private forTests = lazy (catalogOf true)
let private forPrograms = lazy (catalogOf false)

let private none: Native.Own = { RepeatedImports = RepeatedImports.Refused; Folders = []; Code = []; Listed = None }

/// Where two texts of a value begin to differ.
let private difference (what: string) ours theirs =
    if ours = theirs then
        []
    else
        let ours, theirs = $"%A{ours}", $"%A{theirs}"
        let same = Seq.zip ours theirs |> Seq.takeWhile (fun (one, other) -> one = other) |> Seq.length
        let part (text: string) =
            text.Substring(max 0 (same - 200) |> min text.Length) |> fun text -> text.Substring(0, min 500 text.Length)
        [ $"{what}\n--- F#:\n{part ours}\n--- Elm:\n{part theirs}" ]

let private differences (ours: Module) (theirs: Module) = [
    let what = String.Join(".", ours.Id.Name)
    yield! difference $"{what} from" (ours.Id, ours.Path, ours.Document) (theirs.Id, theirs.Path, theirs.Document)
    yield! difference $"{what} source" (ours.SourceText, ours.SourceHash) (theirs.SourceText, theirs.SourceHash)
    yield! difference $"{what} annotations" ours.Annotations theirs.Annotations
    yield! difference $"{what} conditions" ours.Conditions theirs.Conditions
    yield! difference $"{what} invariants" ours.Invariants theirs.Invariants
    yield! difference $"{what} types" ours.Types theirs.Types
    yield! difference $"{what} exports" ours.Exports theirs.Exports
    yield! difference $"{what} externals" ours.Externals theirs.Externals
    yield! difference $"{what} sites" ours.Sites theirs.Sites
    let names (item: Module) =
        item.Definitions |> List.map (fun (recursive, all) -> recursive, all |> List.map _.Name.Name)
    yield! difference $"{what} order" (names ours) (names theirs)
    if names ours = names theirs then
        for one, other in List.zip (Definitions.ofModule ours) (Definitions.ofModule theirs) do
            yield! difference $"{what}.{one.Name.Name}" one other
]

let rec private used (expression: Expr) = [
    match expression.Form with
    | Form.Global(name, _) -> name.Module
    | _ -> ()
    yield! Exprs.children expression.Form |> List.collect used
]

/// The project's modules and all that they need, directly or not.
let private reached (modules: Map<ModuleId, Module>) =
    let rec visit found (id: ModuleId) =
        if Set.contains id found then
            found
        else
            Definitions.ofModule modules[id]
            |> List.collect (fun item -> used item.Body)
            |> List.distinct
            |> List.fold visit (Set.add id found)
    modules.Keys |> Seq.filter (fun id -> id.Package = "app") |> Seq.fold visit Set.empty

[<Theory>]
[<InlineData("templates/app", true)>]
[<InlineData("examples/contracts", true)>]
[<InlineData("examples/modbus", false)>]
[<InlineData("examples/protocol", true)>]
[<InlineData("examples/rules", true)>]
[<InlineData("src/DotElm.InElm", true)>]
[<InlineData("tests/DotElm.Tests/fixtures/native", false)>]
[<InlineData("tests/DotElm.Tests/fixtures/types", false)>]
let ``core is the same`` (folder: string, withTests: bool) =
    quickCompiler.Force() |> ignore
    let folder = Path.Combine(root, folder)
    let catalog = if withTests then forTests.Value else forPrograms.Value
    let part = if withTests then Project.Part.Everything else Project.Part.Program
    let read = if withTests then Project.checks else Project.sources
    let sources = read folder |> Host.run |> Result.defaultWith (string >> failwith)
    let held, reply = Held.follow catalog sources (Held.empty catalog)
    Assert.Empty reply.Diagnostics
    let _, ours, _ = Build.prepare catalog held.Snapshot reply.Interfaces Build.empty
    let texts = ours.Values |> Seq.map (fun item -> item.Path, item.SourceText) |> Map.ofSeq
    let text =
        Native.core folder none part
        |> Host.run
        |> Result.defaultWith failwith
        |> Option.defaultWith (fun () -> failwith "The compiler in Elm is not ready.")
        |> fst
    let found = CoreRead.program (fun path -> texts[path]) text
    Assert.Equal<Map<GlobalName, GlobalName>>(Bootstrap.contents catalog, found.Contents)
    let theirs = found.Modules
    let missing = Set.difference (reached ours) (Map.keys theirs |> Set.ofSeq)
    let different = [
        for KeyValue(id, item) in ours do
            match theirs.TryFind id with
            | Some other -> yield! differences item other
            | None -> ()
    ]
    if not missing.IsEmpty || not different.IsEmpty then
        let first = different |> List.truncate 6 |> String.concat "\n\n"
        failwith
            $"{different.Length} differences, and {missing.Count} modules missing: %A{Seq.truncate 5 missing}\n{first}"

[<Fact>]
let ``the source of a library's module is found`` () =
    quickCompiler.Force() |> ignore
    let folder = Path.Combine(root, "tests/DotElm.Tests/fixtures/native")
    let sources = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith)
    match Told.core folder none sources with
    | Some(Told.Program program) ->
        let source = program.Modules[{ Package = "dotelm/filesystem@1.0.0"; Name = [ "FileSystem" ] }].SourceText
        Assert.Contains("module FileSystem exposing", source)
    | other -> failwith $"%A{other}"

/// All that people see of an answer, and what it rests on.
let private seen (report: Checks.Report) =
    report.Answers
    |> List.map (fun answer ->
        answer.Property, answer.Verdict, answer.Counterexample, answer.Diagnostic, answer.Lemmas, answer.StandsAlone)

[<Theory>]
[<InlineData "examples/contracts">]
[<InlineData "examples/protocol">]
[<InlineData "examples/rules">]
let ``the same is proved of it`` (folder: string) =
    quickCompiler.Force() |> ignore
    let folder = Path.Combine(root, folder)
    let assemblies = typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode
    let sources = Project.checks folder |> Host.run |> Result.defaultWith (string >> failwith)
    let surroundings = TestSurroundings.current ()
    let held, reply = Held.follow forTests.Value sources (Held.empty forTests.Value)
    let _, lowered, _ = Build.prepare forTests.Value held.Snapshot reply.Interfaces Build.empty
    let checkerOf (contents: Map<GlobalName, GlobalName>) =
        Checks.Checker(
            Generate.Library.load assemblies,
            contents,
            surroundings,
            patience = TestSurroundings.patience,
            clock = TestSurroundings.calm
        )
    let proved (program: CoreRead.Program) = Everything.proveCore (checkerOf program.Contents) program
    let ours = proved { Contents = Bootstrap.contents forTests.Value; Modules = lowered }
    match Told.core folder none sources with
    | Some(Told.Program program) ->
        let theirs = proved program
        Assert.NotEmpty ours.Answers
        for one, other in List.zip (seen ours) (seen theirs) do
            match difference "an answer" one other with
            | [] -> ()
            | found -> failwith (String.concat "\n" found)
        Assert.Equal(ours.Notice, theirs.Notice)
    | other -> failwith $"%A{other}"
