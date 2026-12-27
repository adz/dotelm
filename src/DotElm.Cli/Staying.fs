/// The compiler for someone who asks again and again about one project: it stays running, and checks only what an edit
/// can touch. Its answers are those of a new one.
module DotElm.Cli.Staying

open System
open System.IO
open System.Reflection
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Programs

/// With more files than this that are not as they were at the start, beginning again is quicker for the next question.
[<Literal>]
let private MostChanged = 25

/// Only a fault in the compiler would take this long.
[<Literal>]
let private Milliseconds = 600_000

/// The compiler reads the libraries at its start. Those that come with the tool stay as they are, and these are the
/// sizes and times of the others.
let private stampOf (library: Native.Own) : Flow<Host, string, (string * int64 * DateTimeOffset) list> =
    let stamps folder pattern depth = flow {
        let! there = FileSystem.directoryExists folder
        let! found = if there then FileSystem.enumerateFileSystemInfos folder pattern depth else Flow.succeed []
        return [ for file in found -> file.FullPath, file.Size, file.LastWriteTimeUtc ]
    }
    library.Folders
    |> Flow.traverse (fun folder -> flow {
        let! beside = stamps folder "*.json" SearchOption.TopDirectoryOnly
        let! modules = stamps (Path.Combine(folder, "src")) "*.elm" SearchOption.AllDirectories
        return beside @ modules
    })
    |> Flow.map List.concat
    |> Flow.mapError string

type private Running = {
    Compiler: Conversation
    Assemblies: Assembly list
    Library: Native.Own
    Stamp: (string * int64 * DateTimeOffset) list
    /// The text of each file as it was then.
    Files: Map<string, string>
}

/// Answers what the compiler has to know first, given the assemblies that the project's programs can need.
type Answering = Assembly list -> string list -> Flow<Host, string, string list>

/// What a compiler that stays does.
type Kind =
    /// It answers `service` and `editor`, and asks nothing.
    | ForEditors
    /// It answers `prove` for the program, its rules and its tests, once when it starts and then after each edit.
    | ForRules

let private partOf kind =
    match kind with
    | ForEditors -> Project.Part.Program
    | ForRules -> Project.Part.Everything

/// Whether the compiler can answer from what it knew at its start, and with which files.
let private changedSince (start: Map<string, string>) (now: Map<string, string>) =
    let changed = now |> Map.filter (fun path text -> Map.tryFind path start <> Some text) |> Map.toList
    let gone = start |> Map.keys |> Seq.filter (fun path -> not (now.ContainsKey path)) |> List.ofSeq
    changed, gone

/// The compiler's answer to a question that it was just asked, if it has one.
let private heard (compiler: Conversation) (answer: string list -> Flow<Host, string, string list>) =
    let rec next (said: Result<string, Ended>) : Flow<Host, string, string option> = flow {
        match said with
        | Ok line when line.StartsWith("1 ", StringComparison.Ordinal) -> return Some(Told.plain (line.Substring 2))
        | Ok line when line.StartsWith("? ", StringComparison.Ordinal) ->
            let questions = (Told.plain (line.Substring 2)).Split('\n', StringSplitOptions.RemoveEmptyEntries)
            let! answers = answer (List.ofArray questions)
            let! said = Flow.fromBlocking (fun _ -> compiler.Ask((Talk.told answers).TrimEnd '\n', Milliseconds))
            return! next said
        | _ -> return None
    }
    next

/// It starts at the first question, and once more when a library or much of the project has changed. `begins` is told
/// when it does.
type Staying(project: string, kind: Kind, begins: unit -> unit) =
    let mutable running: Running option = None
    let mutable starts, answers = 0, 0
    let part = partOf kind

    let stop () =
        running |> Option.iter (fun it -> (it.Compiler :> IDisposable).Dispose())
        running <- None

    /// Gives what it says when it has started.
    let start library stamp files (answer: Answering) : Flow<Host, string, string option> =
        let wish =
            match kind with
            | ForEditors -> "stay"
            | ForRules -> "stay --rules"
        begins ()
        starts <- starts + 1
        Native.staying project library part wish (Map.toList files) (fun assemblies program arguments -> flow {
            let compiler =
                new Conversation(
                    {
                        Program = program
                        Arguments = arguments
                        Environment = []
                        Names = []
                        MemoryBytes = None
                        ReplyCharacters = Int32.MaxValue
                        ErrorBytes = 1024L * 1024L
                    }
                )
            running <-
                Some { Compiler = compiler; Assemblies = assemblies; Library = library; Stamp = stamp; Files = files }
            let! said = Flow.fromBlocking (fun _ -> compiler.Hear Milliseconds)
            return! heard compiler (answer assemblies) said
        })

    let isUsable library stamp files (it: Running) =
        let changed, gone = changedSince it.Files files
        it.Library = library && it.Stamp = stamp && changed.Length + gone.Length <= MostChanged

    let ask (it: Running) (wanted: string) (files: Map<string, string>) (answer: Answering) =
        let changed, gone = changedSince it.Files files
        let words =
            if gone.IsEmpty then
                wanted
            else
                let gone = gone |> List.map (fun path -> path.Replace(" ", "%20")) |> String.concat ","
                $"{wanted} --without={gone}"
        Native.withTexts changed (fun given -> flow {
            let lines = words :: [ for file in given -> $"{file.Name}={file.Path}" ]
            let question = String.concat "\n" (string lines.Length :: lines)
            let! said = Flow.fromBlocking (fun _ -> it.Compiler.Ask(question, Milliseconds))
            match said with
            | Error _ ->
                stop ()
                return None
            | said -> return! heard it.Compiler (answer it.Assemblies) said
        })

    /// The answer about a program that has these texts and no others. None when it has none, and a new compiler then
    /// says why. One question at a time.
    member _.TryAsk
        (library: Native.Own, texts: (string * string) list, wanted: string, answer: Answering)
        : Flow<Host, string, string option> =
        flow {
            let files = Map.ofList texts
            let! stamp = stampOf library
            let! found = flow {
                match running, kind with
                | Some it, _ when isUsable library stamp files it -> return! ask it wanted files answer
                | _ ->
                    stop ()
                    match! start library stamp files answer with
                    | Some said when kind = ForRules -> return Some said
                    | Some _ -> return! ask running.Value wanted files answer
                    | None ->
                        stop ()
                        return None
            }
            if found.IsSome then answers <- answers + 1
            return found
        }
        // It may still be waiting for the answer to what it asked.
        |> Flow.onExit (function
            | Exit.Success _ -> Flow.succeed ()
            | Exit.Failure _ -> Flow.sync stop)

    /// The files that it knew at its start. An edit is what differs from those.
    member _.Start = running |> Option.map _.Files

    /// The tests after an edit, as `testsAgain` in the compiler gives them, and what their program can need. `also` has
    /// those that have to be in it whatever was edited. None when the whole program is needed.
    member _.TryTests(library: Native.Own, texts: (string * string) list, also: string list) = flow {
        let files = Map.ofList texts
        let! stamp = stampOf library
        match running with
        | Some it when kind = ForRules && isUsable library stamp files it ->
            let noAnswers _ _ = Flow.fail "The tests need no answers."
            let! found = ask it (String.concat " " ("tests" :: also)) files noAnswers
            return found |> Option.map (fun text -> text, it.Assemblies)
        | _ -> return None
    }

    /// The answer to `service` or `editor`.
    member this.Ask(library: Native.Own, texts: (string * string) list, wanted: string) = flow {
        let noAnswers _ _ = Flow.fail "An editor's question needs no answers."
        match! this.TryAsk(library, texts, wanted, noAnswers) with
        | Some answer -> return answer
        | None -> return! Native.said project library part texts wanted
    }

    /// How often it was started, and how many questions it answered itself.
    member _.Work = starts, answers

    interface IDisposable with
        member _.Dispose() = stop ()

let forEditors project = new Staying(project, ForEditors, ignore)
