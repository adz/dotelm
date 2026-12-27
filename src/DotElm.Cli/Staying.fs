/// The compiler for someone who asks again and again about one project: it stays running, and checks only what an edit
/// can touch. Its answers are those of a new one.
module DotElm.Cli.Staying

open System
open System.IO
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
    Library: Native.Own
    Stamp: (string * int64 * DateTimeOffset) list
    /// The text of each file as it was then.
    Files: Map<string, string>
}

/// Whether the compiler can answer from what it knew at its start, and with which files.
let private changedSince (start: Map<string, string>) (now: Map<string, string>) =
    let changed = now |> Map.filter (fun path text -> Map.tryFind path start <> Some text) |> Map.toList
    let gone = start |> Map.keys |> Seq.filter (fun path -> not (now.ContainsKey path)) |> List.ofSeq
    changed, gone

/// It starts at the first question, and once more when a library or much of the project has changed.
type Staying(project: string) =
    let mutable running: Running option = None
    let mutable starts, answers = 0, 0

    let stop () =
        running |> Option.iter (fun it -> (it.Compiler :> IDisposable).Dispose())
        running <- None

    let start library stamp files : Flow<Host, string, Running option> =
        Native.staying project library (Map.toList files) (fun program arguments ->
            Flow.fromBlocking (fun _ ->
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
                match compiler.Hear Milliseconds with
                | Ok "ready" -> Some { Compiler = compiler; Library = library; Stamp = stamp; Files = files }
                | _ ->
                    (compiler :> IDisposable).Dispose()
                    None))

    /// None when it could not answer. A new compiler then says why.
    let ask (it: Running) (wanted: string) (files: Map<string, string>) : Flow<Host, string, string option> =
        let changed, gone = changedSince it.Files files
        let words =
            if gone.IsEmpty then
                wanted
            else
                let gone = gone |> List.map (fun path -> path.Replace(" ", "%20")) |> String.concat ","
                $"{wanted} --without={gone}"
        Native.withTexts changed (fun given ->
            let lines = words :: [ for file in given -> $"{file.Name}={file.Path}" ]
            let question = String.concat "\n" (string lines.Length :: lines)
            Flow.fromBlocking (fun _ ->
                match it.Compiler.Ask(question, Milliseconds) with
                | Ok answer when answer.StartsWith("1 ", StringComparison.Ordinal) ->
                    Some(Told.plain (answer.Substring 2))
                | Ok _ -> None
                | Error _ ->
                    stop ()
                    None))

    /// The answer to `service` or `editor`, about a program that has these texts and no others. One question at a time.
    member _.Ask
        (library: Native.Own, texts: (string * string) list, wanted: string)
        : Flow<Host, string, string> =
        flow {
            let files = Map.ofList texts
            let! stamp = stampOf library
            let isUsable (it: Running) =
                let changed, gone = changedSince it.Files files
                it.Library = library && it.Stamp = stamp && changed.Length + gone.Length <= MostChanged
            if not (Option.exists isUsable running) then
                stop ()
                let! started = start library stamp files
                running <- started
                starts <- starts + 1
            let! answer =
                match running with
                | Some it -> ask it wanted files
                | None -> Flow.succeed None
            match answer with
            | Some answer ->
                answers <- answers + 1
                return answer
            | None -> return! Native.said project library Project.Part.Program texts wanted
        }

    /// How often it was started, and how many questions it answered itself.
    member _.Work = starts, answers

    interface IDisposable with
        member _.Dispose() = stop ()
