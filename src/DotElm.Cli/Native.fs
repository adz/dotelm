/// Makes a program that needs no .NET: the compiler that is written in Elm turns the project into C, and gcc or clang
/// makes the program of that. That compiler is such a program itself, made here the first time that it is needed.
module DotElm.Cli.Native

open System
open System.IO
open System.Reflection
open System.Security.Cryptography
open System.Text
open Axial
open Axial.FileSystem
open Axial.Telemetry
open DotElm
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Generate
open DotElm.Core
open DotElm.Programs

/// The compiler's own Elm, and the C that goes with every program.
let private home = Path.Combine(Project.libraries, "native")

let private code = Path.Combine(home, "c")

/// How the compiler knows a file, and where it is.
type Given = { Name: string; Path: string }

let private argument given = $"{given.Name}={given.Path}"

let private wholeFile path = FileSystem.readAllText path |> Flow.mapError string

let private under (folder: string) (name: string) (pattern: string) : Flow<Host, string, Given list> =
    FileSystem.getFiles folder pattern SearchOption.AllDirectories
    |> Flow.mapError string
    |> Flow.map (fun found -> [
        for path in Array.sortWith (fun (one: string) other -> String.CompareOrdinal(one, other)) found ->
            { Name = $"{name}/" + Path.GetRelativePath(folder, path).Replace('\\', '/'); Path = path }
    ])

/// What the names of all libraries begin with.
[<Literal>]
let private InPackages = "packages/"

/// The Elm of a library, under the name that the compiler looks for libraries by.
let private library (folder: string) : Flow<Host, string, Given list> = flow {
    let folder = Path.GetFullPath folder
    let name = InPackages + Path.GetFileName folder
    let! modules = under (Path.Combine(folder, "src")) $"{name}/src" "*.elm"
    return { Name = $"{name}/elm.json"; Path = Path.Combine(folder, "elm.json") } :: modules
}

/// What comes with every program: the signatures and the elm/* packages.
let private packages: Flow<Host, string, Given list> = flow {
    let at name = Path.Combine(Project.libraries, name)
    let! signatures = under (at "library-signatures") "library-signatures" "*.txt"
    let! manifests = under (at "vendor") "vendor" "elm.json"
    let! modules = under (at "vendor") "vendor" "*.elm"
    return signatures @ manifests @ modules
}

/// The part of Elm's own library for text that is written in Elm instead of C.
let private text = { Name = "src/NativeText.elm"; Path = Path.Combine(home, "src", "NativeText.elm") }

let private refused (what: string) problem =
    match problem with
    | Tools.Problem.NotStarted reason -> $"{what} could not be started: {reason}"
    | Tools.Problem.Refused reason
    | Tools.Problem.Interrupted reason -> reason

/// The compiler names what it has no C for as Elm's own library does inside.
let private explained (reason: string) =
    let missing = "C has nothing for "
    let lines = reason.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
    match lines |> List.partition _.StartsWith(missing, StringComparison.Ordinal) with
    | [], _ -> reason
    | without, others ->
        let named (inside: string) =
            let name = inside.Replace("Elm.Kernel.", "").Split('#')[0]
            match name.Split('.')[0] with
            | "Json" -> "elm/json"
            | "Bytes" -> "elm/bytes"
            | "File" -> "elm/file"
            | "Http" -> "elm/http"
            | "Regex" -> "elm/regex"
            | "VirtualDom" -> "elm/html"
            | _ -> name
        let names = [ for line in without -> named (line.Substring missing.Length) ]
        let names = names |> List.distinct |> String.concat ", "
        others @ [ $"Native programs cannot use this yet: {names}. Leave --target out for a program that .NET runs." ]
        |> String.concat "\n"

let private noCompiler =
    "A native program is made with gcc or clang, and neither could be started. Install one, as with "
    + "`sudo dnf install gcc` or `sudo apt install gcc`."

/// Runs the first of these C compilers that is installed.
let rec private runFirst (names: string list) (arguments: string list) : Flow<Host, string, unit> =
    match names with
    | [] -> Flow.fail noCompiler
    | name :: others ->
        Tools.run name arguments code ""
        |> Flow.map ignore
        |> Flow.recover (fun problem ->
            match problem with
            | Tools.Problem.NotStarted _ -> runFirst others arguments
            | Tools.Problem.Refused _
            | Tools.Problem.Interrupted _ -> Flow.fail (refused name problem))

/// The work as a step that `--timings` tells of.
let private step (name: string) (work: Flow<Host, string, 'made>) = Activity.traceOn Timing.source name work

/// `made` is a program in C, and `rest` the file with what is written by hand after it.
let private compileC (effort: string) (made: string) (rest: string) (out: string) : Flow<Host, string, unit> = flow {
    let! rest = wholeFile (Path.Combine(code, rest))
    // Its name is given out once, so that programs made at the same time do not write over each other.
    let! source = FileSystem.getTempFileName |> Flow.mapError string
    let program = $"{out}.{Path.GetFileName source}"
    let drop path = FileSystem.deleteFile path |> Flow.recover (fun _ -> Flow.succeed ())
    let arguments = [ effort; "-w"; "-I"; code; "-o"; program; "-x"; "c"; source; "-lm"; "-pthread" ]
    do!
        flow {
            do! FileSystem.writeAllText source (made + "\n" + rest) |> Flow.mapError string
            do! runFirst [ "gcc"; "clang" ] arguments |> step "the C compiler"
            // It gets its name when all of it is there, so a program that runs keeps its old file.
            do! FileSystem.moveFile program out true |> Flow.mapError string
        }
        |> Flow.ensuring (Flow.bind (fun () -> drop program) (drop source))
}

/// What the compiler's program is made of. The last two work in memory of their own, which is given back.
let wanted = "Compiler.compiled Project.checkOne Parsing.parse"

/// The compiler in Elm makes C of itself, run by .NET.
let private bootstrapped (own: Given list) : Flow<Host, string, string> = flow {
    let! sources =
        own
        |> Flow.traverse (fun given ->
            wholeFile given.Path
            |> Flow.map (fun text ->
                let name = given.Name.Substring(4).Replace(".elm", "").Split '/' |> List.ofArray
                { Id = { Package = "app"; Name = name }; Path = given.Name; Text = text }))
    let! catalog = Catalogs.load Project.libraries |> Flow.mapError Diagnostics.text
    let! image = Build.program "NativeCompiler" catalog [ typeof<Order>.Assembly ] sources Build.Purpose.Call
    let! packages = packages
    let pairs given =
        given
        |> Flow.traverse (fun item ->
            wholeFile item.Path |> Flow.map (fun text -> ElmTuple<string, string>(item.Name, text)))
        |> Flow.map (fun pairs -> ElmList<ElmTuple<string, string>>.Of(List.toArray pairs))
    let! packages = pairs packages
    let! files = pairs own
    let method = (Assembly.Load image).GetType("Compiler").GetMethod "compiled"
    let answer =
        method.Invoke(null, BindingFlags.DoNotWrapExceptions, null, [| wanted; packages; files |], null)
        :?> ElmTuple<bool, string>
    return! if answer.Item0 then Ok answer.Item1 else Error answer.Item1
}

/// The code of the libraries that come with the tool.
let private provided = typeof<Order>.Assembly :: Libraries.officialCode

/// Where this version of the compiler is, or will be. Beside it is what those libraries provide.
let private place: Flow<Host, string, Given list * string> = flow {
    let! own = under (Path.Combine(home, "src")) "src" "*.elm"
    let! written = under code "c" "*"
    let! texts = own @ written |> Flow.traverse (fun given -> wholeFile given.Path)
    // Another build of a library has another number, also when nothing else about it changed.
    let versions = provided |> List.map (fun library -> string library.ManifestModule.ModuleVersionId)
    let version = Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(String.Concat(texts @ versions))))
    return own, Path.Combine(home, "made", $"compiler-{version.Substring(0, 16)}")
}

let private listOf program = program + ".provided"

/// The compiler as a program, which is made again when this tool has another version of it.
let compiler: Flow<Host, string, string> = flow {
    let! own, program = place
    let! there = FileSystem.fileExists program |> Flow.mapError string
    if not there then
        do! FileSystem.createDirectory (Path.GetDirectoryName program) |> Flow.mapError string
        let! made = bootstrapped own |> step "the compiler in Elm, for the first time"
        do!
            Files.writeAtomic (listOf program) (Encoding.UTF8.GetBytes(Provided.text (Library.load provided)))
            |> Flow.mapError string
        do! compileC "-O2" made "compiler.c" program
    return program
}

/// Whether the compiler has to be made first, which takes much longer than any program.
let isFirst () =
    match place |> Flow.bind (snd >> FileSystem.fileExists >> Flow.mapError string) |> Host.run with
    | Ok there -> not there
    | Error _ -> true

/// The packages that only tests may use.
let private forTests: Flow<Host, string, Given list> = flow {
    let at name = Path.Combine(Project.libraries, name)
    let! signatures = under (at "verification-signatures") "library-signatures" "*.txt"
    let! support = under (at "verification-support") "verification-support" "*.*"
    return signatures @ support
}

/// The test library as it runs tests: with a module more that starts them, and with calls that tell how far it is. Each
/// of these files goes instead of the one with the same name.
let private forRunning: Flow<Host, string, Given list> = flow {
    let! tests = forTests
    let folder = Path.Combine(Project.libraries, "verification-tests")
    let package = "vendor/elm-explorations-test"
    let signature = "elm-explorations-test.txt"
    let! modules = under (Path.Combine(folder, "Test")) $"{package}/src/Test" "*.elm"
    let changed = [
        { Name = $"library-signatures/{signature}"; Path = Path.Combine(folder, signature) }
        { Name = $"{package}/elm.json"; Path = Path.Combine(folder, "elm.json") }
        yield! modules
    ]
    return tests @ changed
}

/// The later of two files with one name goes instead of the earlier one.
let private lastCounts (given: Given list) = given |> List.rev |> List.distinctBy _.Name |> List.rev

/// The Elm files in this folder of the project, if there is one.
let private ownIn (project: string) part : Flow<Host, string, Given list> = flow {
    let folder = Path.Combine(Path.GetFullPath project, part)
    let! there = FileSystem.directoryExists folder |> Flow.mapError string
    if there then return! under folder part "*.elm" else return []
}

/// What the compiler reads: everything of the packages and of the libraries in these folders, and what the project has
/// in these folders of its own.
let private files project (libraries: string list) parts : Flow<Host, string, Given list * Given list> = flow {
    let! packages = packages
    let! libraries = libraries |> Flow.traverse library
    let! own = parts |> Flow.traverse (ownIn project)
    return packages @ List.concat libraries, List.concat own
}

let private written
    compiler
    (wanted: string)
    (given: Given list)
    (own: Given list)
    : Flow<Host, Tools.Problem, string> =
    Tools.run compiler (wanted :: List.map argument given @ "--" :: List.map argument own) home ""
    |> Flow.map Encoding.UTF8.GetString
    |> Activity.traceOn Timing.source "the compiler in Elm"

/// What a project has beside its sources: its rule for a type named in two imports, and the libraries that do not come
/// with the tool, by their folders and the .NET code of some. `Listed` has the names of the only packages that it may
/// import from.
type Own = { RepeatedImports: RepeatedImports; Folders: string list; Code: Assembly list; Listed: string list option }

/// What is wanted, with what holds for the whole project.
let private withRules (library: Own) (wanted: string) =
    [
        wanted
        if library.RepeatedImports = RepeatedImports.LastCounts then "--last-import-counts"
        yield! library.Listed |> Option.map (String.concat "," >> (+) "--listed=") |> Option.toList
    ]
    |> String.concat " "

/// The compiler and all that it reads for a project. Nothing when it has not been made yet, which takes too long to
/// wait for, or when a library is not right, which it takes for granted.
let private ready project (library: Own) parts : Flow<Host, string, (string * Given list * Given list) option> = flow {
    let! _, program = place
    let! there = FileSystem.fileExists program |> Flow.mapError string
    let! areSound =
        if there && not library.Folders.IsEmpty then
            Catalogs.areSound Project.libraries (Libraries.official @ library.Folders)
        else
            Flow.succeed there
    if areSound then
        let! given, own = files project (Libraries.official @ library.Folders) parts
        return Some(program, given, own)
    else
        return None
}

/// What the compiler answers, and all the files that it read.
let private asked
    project
    (library: Own)
    (part: Project.Part)
    wanted
    : Flow<Host, string, (string * Given list) option> =
    flow {
        match! ready project library (Project.foldersOf part) with
        | None -> return None
        | Some(program, given, own) ->
            let! forTests = if part = Project.Part.Everything then forTests else Flow.succeed []
            let given = given @ forTests
            return!
                written program (withRules library wanted) given own
                |> Flow.map (fun answer -> Some(answer, given @ own))
                |> Flow.mapError (refused "The compiler in Elm")
    }

/// Every error in a project, as `Told.elm` writes them. Nothing when the compiler is not ready for it.
let errors project library isLibrary part : Flow<Host, string, string option> =
    asked project library part (if isLibrary then "check --library" else "check") |> Flow.map (Option.map fst)

/// The modules of a project and of the libraries that they need, as `CoreTold.elm` writes them, or the errors as
/// `Told.elm` does. Beside it is where the files are that it names.
let core project library part : Flow<Host, string, (string * Map<string, string>) option> =
    // What it writes has the path of a library's module without where the libraries are.
    let named file =
        (if file.Name.StartsWith(InPackages, StringComparison.Ordinal) then
             file.Name.Substring InPackages.Length
         else
             file.Name),
        file.Path
    asked project library part "core"
    |> Flow.map (Option.map (fun (answer, given) -> answer, given |> List.map named |> Map.ofList))

/// The text of a .NET program and the assemblies that it can need, made of this part of the project.
/// Nothing when the compiler is not ready for it, or when it refuses the program.
let assembly
    (project: string)
    (library: Own)
    (part: Project.Part)
    (wanted: string)
    : Flow<Host, string, (string * Assembly list) option> =
    let ask program place given own provided = flow {
        let! known = wholeFile (listOf program)
        do! FileSystem.writeAllText place (Provided.text provided) |> Flow.mapError string
        let given = { Name = "provided"; Path = listOf program } :: { Name = "provided-own"; Path = place } :: given
        return!
            written program (withRules library wanted) given own
            |> Flow.map (fun text -> Some(text, Provided.assembliesOf known @ Provided.assemblies provided))
            |> Flow.recover (fun problem ->
                match problem with
                | Tools.Problem.Refused reason when reason <> "" -> Flow.succeed None
                | other -> Flow.fail (refused "The compiler in Elm" other))
    }
    flow {
        match! ready project library (Project.foldersOf part) with
        | None -> return None
        | Some(program, given, own) ->
            let! tests = if part = Project.Part.Everything then forRunning else Flow.succeed []
            let provided = Timing.step "its .NET code" (fun () -> Library.load library.Code)
            let! place = FileSystem.getTempFileName |> Flow.mapError string
            return!
                ask program place (lastCounts (given @ tests)) own provided
                |> Flow.ensuring (FileSystem.deleteFile place |> Flow.recover (fun _ -> Flow.succeed ()))
    }

/// Makes the program `out` of the project's sources, which are known to have no errors. `libraries` are folders, and
/// `main` is a `Terminal.Command`.
let build (project: string) (libraries: string list) (main: string) (out: string) : Flow<Host, string, unit> = flow {
    let! compiler = compiler
    let! given, own = files project libraries (Project.foldersOf Project.Part.Program)
    let! made =
        written compiler main given (own @ [ text ])
        |> Flow.mapError (refused "The compiler for native programs" >> explained)
    let out = Path.GetFullPath out
    do! FileSystem.createDirectory (Path.GetDirectoryName out) |> Flow.mapError string
    do! compileC "-O2" made "program.c" out
}
