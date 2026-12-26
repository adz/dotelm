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
open DotElm.Core
open DotElm.Programs

/// The compiler's own Elm, and the C that goes with every program.
let private home = Path.Combine(Project.libraries, "native")

let private code = Path.Combine(home, "c")

/// How the compiler knows a file, and where it is.
type private Given = { Name: string; Path: string }

let private argument given = $"{given.Name}={given.Path}"

let private wholeFile path = FileSystem.readAllText path |> Flow.mapError string

let private under (folder: string) (name: string) (pattern: string) : Flow<Host, string, Given list> =
    FileSystem.getFiles folder pattern SearchOption.AllDirectories
    |> Flow.mapError string
    |> Flow.map (fun found -> [
        for path in Array.sortWith (fun (one: string) other -> String.CompareOrdinal(one, other)) found ->
            { Name = $"{name}/" + Path.GetRelativePath(folder, path).Replace('\\', '/'); Path = path }
    ])

/// The Elm of a library, under the name that the compiler looks for libraries by.
let private library (folder: string) : Flow<Host, string, Given list> = flow {
    let folder = Path.GetFullPath folder
    let name = "builtin/" + Path.GetFileName folder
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
    let source, program = out + ".c", out + ".new"
    do! FileSystem.writeAllText source (made + "\n" + rest) |> Flow.mapError string
    let arguments = [ effort; "-w"; "-I"; code; "-o"; program; source; "-lm"; "-pthread" ]
    do! runFirst [ "gcc"; "clang" ] arguments |> step "the C compiler"
    // It gets its name when all of it is there, so a program that runs keeps its old file.
    do! FileSystem.moveFile program out true |> Flow.mapError string
    do! FileSystem.deleteFile source |> Flow.mapError string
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

/// The compiler as a program, which is made again when this tool has another version of it.
let compiler: Flow<Host, string, string> = flow {
    let! own = under (Path.Combine(home, "src")) "src" "*.elm"
    let! written = under code "c" "*"
    let! texts = own @ written |> Flow.traverse (fun given -> wholeFile given.Path)
    let version = Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(String.Concat texts))).Substring(0, 16)
    let program = Path.Combine(home, "made", $"compiler-{version}")
    let! there = FileSystem.fileExists program |> Flow.mapError string
    if not there then
        do! FileSystem.createDirectory (Path.GetDirectoryName program) |> Flow.mapError string
        let! made = bootstrapped own |> step "the compiler in Elm, for the first time"
        do! compileC "-O1" made "compiler.c" program
    return program
}

/// Whether the compiler has to be made first, which takes much longer than any program.
let isFirst () =
    match FileSystem.directoryExists (Path.Combine(home, "made")) |> Host.run with
    | Ok there -> not there
    | Error _ -> true

/// Makes the program `out` of the project's sources, which are known to have no errors. `libraries` are folders, and
/// `main` is a `Terminal.Command`.
let build (project: string) (libraries: string list) (main: string) (out: string) : Flow<Host, string, unit> = flow {
    let! compiler = compiler
    let! packages = packages
    let! libraries = libraries |> Flow.traverse library
    let! own = under (Path.Combine(Path.GetFullPath project, "src")) "src" "*.elm"
    let given = packages @ List.concat libraries
    let arguments = main :: List.map argument given @ "--" :: List.map argument (own @ [ text ])
    let! made =
        Tools.run compiler arguments home ""
        |> Flow.mapError (refused "The compiler for native programs" >> explained)
        |> step "the compiler in Elm"
    let out = Path.GetFullPath out
    do! FileSystem.createDirectory (Path.GetDirectoryName out) |> Flow.mapError string
    do! compileC "-O2" (Encoding.UTF8.GetString made) "program.c" out
}
