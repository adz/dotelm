/// Makes a program that needs no .NET: the compiler that is written in Elm turns the project into C, and gcc or clang
/// makes the program of that. That compiler is such a program itself, made here the first time that it is needed.
module DotElm.Cli.Native

open System
open System.IO
open System.IO.Compression
open System.Reflection
open System.Security.Cryptography
open System.Text
open Axial
open Axial.FileSystem
open Axial.Telemetry
open DotElm
open DotElm.Cli.Host
open DotElm.Cli.Sources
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

/// The Elm of a library and its lists for `dotelm bind`, under the name that the compiler looks for libraries by.
let private library (folder: string) : Flow<Host, string, Given list> = flow {
    let folder = Path.GetFullPath folder
    let name = InPackages + Path.GetFileName folder
    let! modules = under (Path.Combine(folder, "src")) $"{name}/src" "*.elm"
    let! beside = FileSystem.getFiles folder "*.bind.json" SearchOption.TopDirectoryOnly |> Flow.mapError string
    return [
        { Name = $"{name}/elm.json"; Path = Path.Combine(folder, "elm.json") }
        for path in Array.sort beside do
            { Name = $"{name}/{Path.GetFileName path}"; Path = path }
        yield! modules
    ]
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
            match name, name.Split('.')[0] with
            | "Scheduler.spawn", _ -> "Process.spawn"
            | "Scheduler.kill", _ -> "Process.kill"
            | _, "Json" -> "elm/json"
            | _, "File" -> "elm/file"
            | _, "Http" -> "elm/http"
            | _, "Regex" -> "elm/regex"
            | _, "VirtualDom" -> "elm/html"
            | _ -> name
        let names = [ for line in without -> named (line.Substring missing.Length) ]
        let names = names |> List.distinct |> String.concat ", "
        others @ [ $"A program through C cannot use this yet: {names}. `--as exe` without `--target c` can." ]
        |> String.concat "\n"

let private noCompiler =
    "A native program is made with gcc or clang, and neither could be started. Install one, as with "
    + "`sudo dnf install gcc` or `sudo apt install gcc`."

let internal noZig =
    "A program for another system is made with zig, which could not be started. Install it, as with `mise use zig`, "
    + "or from https://ziglang.org/download."

/// The compiler for Windows is made elsewhere, so that nobody needs a C compiler there.
let private noneForWindows (program: string) =
    $"This dotelm lacks its compiler for Windows, {program}. Install a package that was made for Windows, or run "
    + "`dotelm prepare --for win-x64` on Linux and copy the file."

/// A C compiler. What a new one refuses goes to the next, and what gcc or clang refuses is a mistake of ours.
type internal CCompiler = { Command: string; Options: string list; IsNew: bool }

let private usual = [ for name in [ "gcc"; "clang" ] -> { Command = name; Options = []; IsNew = false } ]

/// For the compiler's own program, which FTLC makes forty times as fast. With `-g` it writes the names of the
/// functions, which `deep.h` looks for.
let private forItself = { Command = "ftlc"; Options = [ "-g" ]; IsNew = true } :: usual

let private zig options = { Command = "zig"; Options = "cc" :: options; IsNew = false }

/// The systems that a package has a compiler for, as .NET calls them, and what makes it. Those for Linux have the C
/// library in them, so they run on any. They keep the names of their functions, which `deep.h` reads. FTLC makes the
/// fastest one, and is told to make it for every x64 processor. With `-s` no file for a debugger is beside the one for
/// Windows.
let private systems =
    Map [
        "win-x64", [ zig [ "-target"; "x86_64-windows-gnu"; "-s" ] ]
        "linux-x64",
        [
            { Command = "ftlc"; Options = [ "-march=x86-64"; "-g" ]; IsNew = true }
            zig [ "-target"; "x86_64-linux-musl"; "-g0" ]
        ]
        "linux-arm64", [ zig [ "-target"; "aarch64-linux-musl"; "-g0" ] ]
    ]

/// What the compiler that a package brings for a system is called.
let private broughtFor (system: string) (program: string) =
    $"{program}-{system}" + (if system.StartsWith "win" then ".exe" else "")

/// Runs the first of these C compilers that is installed. When none is, `missing` is told.
let rec internal runFirst missing (compilers: CCompiler list) (arguments: string list) : Flow<Host, string, unit> =
    match compilers with
    | [] -> Flow.fail missing
    | first :: others ->
        Tools.run first.Command (first.Options @ arguments) code ""
        |> Flow.map ignore
        |> Flow.recover (fun problem ->
            match problem with
            | Tools.Problem.NotStarted _ -> runFirst missing others arguments
            | Tools.Problem.Refused _ when first.IsNew -> runFirst missing others arguments
            | Tools.Problem.Refused _
            | Tools.Problem.Interrupted _ -> Flow.fail (refused first.Command problem))

/// The work as a step that `--timings` tells of.
let private step (name: string) (work: Flow<Host, string, 'made>) = Activity.traceOn Timing.source name work

/// `made` is a program in C, and `rest` the file with what is written by hand after it.
let private compileC compilers effort (made: string) rest (out: string) : Flow<Host, string, unit> = flow {
    let! rest =
        match rest with
        | Some name -> wholeFile (Path.Combine(code, name))
        | None -> Flow.succeed ""
    let missing =
        match compilers with
        | [ compiler ] when compiler.Command <> "zig" ->
            $"The selected C compiler, {compiler.Command}, is not on the PATH."
        | _ when compilers |> List.exists (fun compiler -> compiler.Command = "zig") -> noZig
        | _ -> noCompiler
    // Its name is given out once, so that programs made at the same time do not write over each other.
    let! source = FileSystem.getTempFileName |> Flow.mapError string
    let program = $"{out}.{Path.GetFileName source}"
    let drop path = FileSystem.deleteFile path |> Flow.recover (fun _ -> Flow.succeed ())
    let arguments = [ effort; "-w"; "-I"; code; "-o"; program; "-x"; "c"; source; "-lm"; "-pthread" ]
    do!
        flow {
            do! FileSystem.writeAllText source (made + "\n" + rest) |> Flow.mapError string
            do! runFirst missing compilers arguments |> step "the C compiler"
            // It gets its name when all of it is there, so a program that runs keeps its old file.
            do! FileSystem.moveFile program out true |> Flow.mapError string
        }
        |> Flow.ensuring (Flow.bind (fun () -> drop program) (drop source))
}

/// What the compiler's program is made of. The last two work in memory of their own, which is given back.
let wanted = "Compiler.talk Project.checkOne Parsing.parse"

/// The code of the libraries that come with the tool.
let private provided = typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode

let private versionOf (texts: string list) =
    Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(String.Concat texts))).Substring(0, 16)

/// Does this work once in the life of the process, for what is read of the tool's own files. When it fails, the
/// next one who needs it tries again.
let private once (work: Flow<Host, string, 'found>) : Flow<Host, string, 'found> =
    let before = ref None
    Flow.delay (fun () ->
        match before.Value with
        | Some found -> Flow.succeed found
        | None ->
            work
            |> Flow.map (fun found ->
                before.Value <- Some found
                found))

/// Where this version of the compiler is, or will be, when it is made here. Its name takes some 15 ms,
/// and every question needs it.
let private place: Flow<Host, string, Given list * string> =
    once
    <| flow {
        let! own = under (Path.Combine(home, "src")) "src" "*.elm"
        let! written = under code "c" "*"
        let! texts = own @ written |> Flow.traverse (fun given -> wholeFile given.Path)
        return own, Path.Combine(home, "made", $"compiler-{versionOf texts}")
    }

/// Gives these words to a program. Windows allows 32,767 characters, and the files of one project can take more. So
/// there all but the first are in a file, which `native/on_windows.h` reads.
let private withWords
    (failed: string -> 'problem)
    (words: string list)
    (work: string list -> Flow<Host, 'problem, 'result>)
    =
    let failed (problem: FileSystemError) = failed (string problem)
    if not (OperatingSystem.IsWindows()) then
        work words
    else
        flow {
            let! list = FileSystem.getTempFileName |> Flow.mapError failed
            return!
                flow {
                    do! FileSystem.writeAllText list (String.concat "\n" words.Tail) |> Flow.mapError failed
                    return! work [ words.Head; "@" + list ]
                }
                |> Flow.ensuring (FileSystem.deleteFile list |> Flow.recover (fun _ -> Flow.succeed ()))
        }

let private written
    compiler
    (wanted: string)
    (given: Given list)
    (own: Given list)
    : Flow<Host, Tools.Problem, string> =
    withWords
        Tools.Problem.Interrupted
        (wanted :: List.map argument given @ "--" :: List.map argument own)
        (fun words -> Tools.run compiler words home "")
    |> Flow.map Encoding.UTF8.GetString
    |> Activity.traceOn Timing.source "the compiler in Elm"

/// The C of the last compiler that was good, with everything that it includes. It makes the present one.
let private last = Path.Combine(home, "last.c.gz")

let private unpacked (bytes: byte array) =
    use packed = new GZipStream(new MemoryStream(bytes), CompressionMode.Decompress)
    use text = new StreamReader(packed, Encoding.UTF8)
    text.ReadToEnd()

/// Opens this file when no other program and no other part of this one has it open. After ten minutes something else
/// must be wrong, and what it is gets said.
let private openAlone (path: string) : Flow<Host, string, FileStream> =
    let rec again left =
        FileSystem.openFileWithShare FileMode.OpenOrCreate FileAccess.ReadWrite FileShare.None path
        |> Flow.recover (fun problem ->
            match problem with
            | FileSystemError.Io _ when left > 0 ->
                Flow.sleep (TimeSpan.FromMilliseconds 100.) |> Flow.bind (fun () -> again (left - 1))
            | _ -> Flow.fail problem)
    again 6000 |> Flow.mapError string

/// Making the compiler takes a minute and much memory. When several programs want it for the first time, one makes it
/// and the others wait.
let internal madeOnce program (make: Flow<Host, string, unit>) : Flow<Host, string, string> = flow {
    let! there = FileSystem.fileExists program |> Flow.mapError string
    if not there then
        let mark = program + ".making"
        do! FileSystem.createDirectory (Path.GetDirectoryName program) |> Flow.mapError string
        let alone = flow {
            use! _ = openAlone mark
            let! there = FileSystem.fileExists program |> Flow.mapError string
            if not there then do! make
        }
        do! alone
        // Who waited may have it open now, and has nothing to make any more. On Windows it goes with the last of them.
        do! FileSystem.deleteFile mark |> Flow.recover (fun _ -> Flow.succeed ())
    return program
}

/// The file that tells the compiler what those libraries provide.
let private builtIn: Flow<Host, string, string> = flow {
    // Another build of a library has another number, also when nothing else about it changed.
    let version = provided |> List.map (fun library -> string library.ManifestModule.ModuleVersionId) |> versionOf
    let path = Path.Combine(home, "made", $"provided-{version}")
    let content () = Provided.text (Library.load provided) |> Encoding.UTF8.GetBytes
    let write = Flow.delay (fun () -> Files.writeAtomic path (content ()))
    return! madeOnce path (write |> Flow.mapError string)
}

/// All that the libraries of the tool provide comes from these.
let internal knownAssemblies: Flow<Host, string, Assembly list> =
    builtIn |> Flow.bind wholeFile |> Flow.map Provided.assembliesOf

let private lastCompiler: Flow<Host, string, string> = flow {
    let! packed = FileSystem.readAllBytes last |> Flow.mapError string
    let version = Convert.ToHexString(SHA256.HashData packed).Substring(0, 16)
    let program = Path.Combine(home, "made", $"last-{version}")
    return! madeOnce program (compileC forItself "-O1" (unpacked packed) None program |> step "the last compiler, in C")
}

/// The present compiler in C, which the last one makes.
let private ownC (own: Given list) : Flow<Host, string, string> = flow {
    let! packages = packages
    let! last = lastCompiler
    return! written last wanted packages own |> Flow.mapError (refused "The last compiler")
}

/// The compiler as a program, which is made again when this tool has another version of it. The effort is what the C
/// compiler is told: with less, the program is there sooner and runs slower.
let compilerWith (effort: string) : Flow<Host, string, string> = flow {
    let! own, program = place
    let brought = broughtFor Bundled.system program
    let! isBrought = FileSystem.fileExists brought |> Flow.mapError string
    if isBrought then
        return brought
    elif OperatingSystem.IsWindows() then
        return! Flow.fail (noneForWindows brought)
    else
        let make = flow {
            let! made = ownC own |> step "the compiler in Elm, for the first time"
            do! compileC forItself effort made (Some "compiler.c") program
        }
        return! madeOnce program make
}

let compiler = compilerWith "-O1"

/// Makes everything that this tool puts into its own folder, which can be one that nobody may write to later.
let prepared: Flow<Host, string, string> = builtIn |> Flow.bind (fun _ -> compiler)

/// Makes the compiler for another system too, or for older ones of this kind, and says where it is.
let preparedFor (system: string) : Flow<Host, string, string> = flow {
    match Map.tryFind system systems with
    | None ->
        let known = systems.Keys |> String.concat ", "
        return! Flow.fail $"There is no compiler for {system}. There can be one for: {known}."
    | Some compilers ->
        let! _ = builtIn
        let! own, program = place
        let program = broughtFor system program
        let make = flow {
            let! made = ownC own
            do! compileC compilers "-O1" made (Some "compiler.c") program
        }
        return! madeOnce program make
}

/// Writes the present compiler to a file as the last one that was good.
let keep (path: string) : Flow<Host, string, unit> =
    let rec whole (text: string) : Flow<Host, string, string> =
        text.Split '\n'
        |> List.ofArray
        |> Flow.traverse (fun line ->
            if line.StartsWith("#include \"", StringComparison.Ordinal) then
                wholeFile (Path.Combine(code, line.Split('"')[1])) |> Flow.bind whole
            else
                Flow.succeed line)
        |> Flow.map (String.concat "\n")
    flow {
        let! own, _ = place
        let! made = ownC own
        let! main = wholeFile (Path.Combine(code, "compiler.c"))
        let! text = whole (made + "\n" + main)
        use packed = new MemoryStream()
        do
            use writer = new GZipStream(packed, CompressionLevel.SmallestSize)
            writer.Write(Encoding.UTF8.GetBytes text)
        do! Files.writeAtomic path (packed.ToArray()) |> Flow.mapError string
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
    let! own = Libraries.officialForTests |> Flow.traverse library
    return signatures @ support @ List.concat own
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
    if there then
        let! found = under folder part "*.elm"
        return found |> List.filter (fun given -> not (Project.isMade part given.Name))
    else
        return []
}

/// What the compiler reads: everything of the packages and of the libraries in these folders, and what the project has
/// in these folders of its own.
let private files project (libraries: string list) parts : Flow<Host, string, Given list * Given list> = flow {
    let! packages = packages
    let! libraries = libraries |> Flow.traverse library
    let! own = parts |> Flow.traverse (ownIn project)
    return packages @ List.concat libraries, List.concat own
}

/// What a project has beside its sources: its rules for a type named in two imports and for lines
/// that are missing, and the libraries that do not come
/// with the tool, by their folders and the .NET code of some. `Listed` has the names of the only packages that it may
/// import from. Only a project that `IsLibrary` may have .NET code of its own.
type Own = {
    RepeatedImports: Settings.RepeatedImports
    Unwritten: Settings.Unwritten
    Folders: string list
    Code: Assembly list
    Listed: string list option
    IsLibrary: bool
}

/// What is wanted, with what holds for the whole project.
let withRules (library: Own) (wanted: string) =
    [
        wanted
        if library.RepeatedImports = Settings.RepeatedImports.LastCounts then "--last-import-counts"
        if library.Unwritten = Settings.Unwritten.Refused then "--ask-lines"
        if library.IsLibrary then "--library"
        yield! library.Listed |> Option.map (String.concat "," >> (+) "--listed=") |> Option.toList
    ]
    |> String.concat " "

/// The compiler and all that it reads for a project, or what is wrong with a library. The compiler takes for granted
/// that the libraries are right.
let private ready
    project
    (library: Own)
    parts
    : Flow<Host, string, Result<string * Given list * Given list, Diagnostic list>> =
    flow {
        let! program = compiler
        let! problems =
            if library.Folders.IsEmpty then
                Flow.succeed []
            else
                Catalogs.problems Project.libraries (Libraries.official @ library.Folders)
        if problems.IsEmpty then
            let! given, own = files project (Libraries.official @ library.Folders) parts
            return Ok(program, given, own)
        else
            return Error problems
    }

/// Writes texts where the compiler can read them, for as long as the work goes on. Each has its path in the project.
let withTexts (texts: (string * string) list) (work: Given list -> Flow<Host, string, 'result>) =
    if texts.IsEmpty then
        work []
    else
        flow {
            let! folder = Files.newFolder "dotelm-texts-" |> Flow.mapError string
            let write = flow {
                let! given =
                    List.indexed texts
                    |> Flow.traverse (fun (number, (name, text)) ->
                        let path = Path.Combine(folder, $"{number}.elm")
                        FileSystem.writeAllText path text
                        |> Flow.mapError string
                        |> Flow.map (fun () -> { Name = name; Path = path }))
                return! work given
            }
            return!
                write
                |> Flow.ensuring (FileSystem.deleteDirectory folder true |> Flow.recover (fun _ -> Flow.succeed ()))
        }

/// The assemblies that a program of the project can need, and what they provide, in files that are there for as long as
/// the work goes on.
let private withProvided (library: Own) (work: Assembly list -> Given list -> Flow<Host, string, 'result>) = flow {
    let provided = Timing.step "its .NET code" (fun () -> Library.load library.Code)
    let! builtIn = builtIn
    let! known = wholeFile builtIn
    let! place = FileSystem.getTempFileName |> Flow.mapError string
    let files = [ { Name = "provided"; Path = builtIn }; { Name = "provided-own"; Path = place } ]
    return!
        FileSystem.writeAllText place (Provided.text provided)
        |> Flow.mapError string
        |> Flow.bind (fun () -> work (Provided.assembliesOf known @ Provided.assemblies provided) files)
        |> Flow.ensuring (FileSystem.deleteFile place |> Flow.recover (fun _ -> Flow.succeed ()))
}

/// Any question about a project that needs nothing of .NET, such as `check`, `editor ...`, `uses ...` or `docs ...`.
/// `texts` go instead of the files with those paths, or beside them: what an editor has not saved yet, or a module
/// that only this question needs. With an error in the project, the answer is what `Told.elm` writes of it.
let said project (library: Own) part (texts: (string * string) list) wanted : Flow<Host, string, string> = flow {
    match! ready project library (Project.foldersOf part) with
    | Error problems -> return Told.text problems
    | Ok(program, given, own) ->
        let! forTests = if part = Project.Part.Everything then forTests else Flow.succeed []
        return!
            withTexts texts (fun changed ->
                written program (withRules library wanted) (given @ forTests) (lastCounts (own @ changed))
                |> Flow.mapError (refused "The compiler in Elm"))
}

/// Starts the compiler so that it stays, and gives `start` the assemblies that the project's programs can need, and
/// the compiler's program and arguments. The files with these texts are the whole project, and are there until `start`
/// is done. Nothing when a library is wrong.
let staying
    project
    (library: Own)
    part
    wish
    texts
    (start: Assembly list -> string -> string list -> Flow<Host, string, 'result option>)
    =
    flow {
        match! ready project library [] with
        | Error _ -> return None
        | Ok(program, given, _) ->
            let! tests = if part = Project.Part.Everything then forRunning else Flow.succeed []
            return!
                withProvided library (fun assemblies provided ->
                    withTexts texts (fun own ->
                        let words = [
                            withRules library wish
                            yield! List.map argument (provided @ lastCounts (given @ tests))
                            "--"
                            yield! List.map argument own
                        ]
                        withWords id words (start assemblies program)))
    }

/// Every error in this part of the project.
let errors project library part : Flow<Host, string, Diagnostic list> =
    said project library part [] "check" |> Flow.map Told.read

/// Why there is no program.
type Refusal =
    /// The errors in the project.
    | Errors of Diagnostic list
    /// It has something to prove, and was only wanted without that.
    | HasRules
    /// What is wrong with the project as a whole, which has no place in it.
    | Mistake of string

/// The mark that `Told.mistakes` puts before it.
let private mistake = "mistake\t"

/// The text of a .NET program and the assemblies that it can need, made of this part of the project. The texts are as
/// those of `said`.
let assembly
    (project: string)
    (library: Own)
    (part: Project.Part)
    (texts: (string * string) list)
    (wanted: string)
    : Flow<Host, string, Result<string * Assembly list, Refusal>> =
    let ask program given own assemblies =
        written program (withRules library wanted) given own
        |> Flow.map (fun text -> Ok(text, assemblies))
        |> Flow.recover (fun problem ->
            match problem with
            | Tools.Problem.Refused reason when reason.StartsWith("error\t", StringComparison.Ordinal) ->
                Flow.succeed (Error(Errors(Told.read reason)))
            | Tools.Problem.Refused reason when reason.Trim() = "The project has rules." ->
                Flow.succeed (Error HasRules)
            | Tools.Problem.Refused reason when reason.StartsWith(mistake, StringComparison.Ordinal) ->
                Flow.succeed (Error(Mistake(reason.Substring(mistake.Length).TrimEnd())))
            | other -> Flow.fail (refused "The compiler in Elm" other))
    flow {
        match! ready project library (Project.foldersOf part) with
        | Error problems -> return Error(Errors problems)
        | Ok(program, given, own) ->
            let! tests = if part = Project.Part.Everything then forRunning else Flow.succeed []
            return!
                withProvided library (fun assemblies provided ->
                    withTexts texts (fun changed ->
                        ask program (provided @ lastCounts (given @ tests)) (lastCounts (own @ changed)) assemblies))
    }

/// The last word of the compiler, after it has asked what it needs to know of the project's assemblies. `texts` are
/// files that only this question needs, beside those of the libraries.
let talk
    (project: string)
    (library: Own)
    (part: Project.Part)
    (texts: (string * string) list)
    (wanted: string)
    (answer: Assembly list -> string list -> Flow<Host, string, string list>)
    : Flow<Host, string, string> =
    flow {
        match! ready project library (Project.foldersOf part) with
        | Error problems -> return Told.text problems
        | Ok(program, given, own) ->
            let! tests = if part = Project.Part.Everything then forRunning else Flow.succeed []
            return!
                withProvided library (fun assemblies provided ->
                    withTexts texts (fun more ->
                        let arguments = [
                            withRules library wanted
                            yield! List.map argument (more @ provided @ lastCounts (given @ tests))
                            "--"
                            yield! List.map argument own
                        ]
                        withWords Tools.Problem.Interrupted arguments (fun words ->
                            Talk.run program words (answer assemblies))
                        |> Flow.mapError (refused "The compiler in Elm")))
    }

/// Makes the program `out` of the project, or gives the errors in it. `main` is a `Terminal.Command`.
let build project (library: Own) main out system selected : Flow<Host, string, Result<unit, Diagnostic list>> = flow {
    match! ready project library (Project.foldersOf Project.Part.Program) with
    | Error problems -> return Error problems
    | Ok(compiler, given, own) ->
        let! made =
            written compiler (withRules library ("native " + main)) (lastCounts given) (lastCounts own @ [ text ])
            |> Flow.map Ok
            |> Flow.recover (function
                | Tools.Problem.Refused reason when reason.StartsWith("error\t", StringComparison.Ordinal) ->
                    Flow.succeed (Error(Told.read reason))
                | Tools.Problem.Refused reason when reason.StartsWith(mistake, StringComparison.Ordinal) ->
                    Flow.fail (reason.Substring mistake.Length)
                | other -> Flow.fail (refused "The compiler for native programs" other |> explained))
        match made with
        | Error errors -> return Error errors
        | Ok made ->
            let out = Path.GetFullPath out
            do! FileSystem.createDirectory (Path.GetDirectoryName out) |> Flow.mapError string
            let compilers =
                match system, selected with
                | Some "win-x64", _ -> systems["win-x64"]
                | _, Some name -> [
                    { Command = name; Options = (if name = "ftlc" then [ "-g" ] else []); IsNew = false }
                  ]
                | _ when OperatingSystem.IsWindows() -> systems["win-x64"]
                | _ -> usual
            do! compileC compilers "-O2" made (Some "program.c") out
            return Ok()
}

/// Asks the compiler in Elm about texts alone, without a project or libraries. Two of them may have the same path, as a
/// text before and after it was formatted.
let alone (texts: (string * string) list) (wish: string) : Flow<Host, string, string> = flow {
    let! program = compiler
    return!
        withTexts texts (fun changed ->
            written program wish [] changed |> Flow.mapError (refused "The compiler in Elm"))
}
