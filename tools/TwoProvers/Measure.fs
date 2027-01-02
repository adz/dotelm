/// How long each prover takes when it stays running, and how much memory it uses: for every rule of a project again,
/// and after an edit of one function.
module DotElm.TwoProvers.Measure

open System
open System.Diagnostics
open System.IO
open System.Threading
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.TwoProvers.Asking
open DotElm.TwoProvers.Projects

/// A line such as `src/Table.elm | number < size | size > number` for each edit, of which there is one at a time.
let private editsIn (path: string) (sources: SourceFile list) = [
    for line in File.ReadAllLines path do
        let parts = line.Split " | "
        [
            for source in sources do
                if source.Path.EndsWith(parts[0], StringComparison.Ordinal) then
                    if not (source.Text.Contains parts[1]) then failwith $"There is nothing to edit: {line}"
                    { source with Text = source.Text.Replace(parts[1], parts[2]) }
                else
                    source
        ]
]

let private took (work: unit -> 'result) =
    let watch = Stopwatch.StartNew()
    let result = work ()
    result, watch.Elapsed.TotalMilliseconds

/// .NET gets faster while it runs the same code, so the middle one of these is told of the last half.
let private times = 12

let private median (numbers: float list) = List.sort numbers |> List.item (numbers.Length / 2)

/// The memory of this process and of those that it started, in megabytes.
let private memory () =
    let numberIn (path: string) (name: string) =
        try
            File.ReadLines path
            |> Seq.tryFind _.StartsWith(name, StringComparison.Ordinal)
            |> Option.map (fun line -> int64 (line.Split([| ' '; '\t' |], StringSplitOptions.RemoveEmptyEntries)[1]))
            |> Option.defaultValue 0L
        with _ -> // It ended meanwhile.
            0L
    let all = [
        for folder in Directory.GetDirectories "/proc" do
            match Int32.TryParse(Path.GetFileName folder) with
            | true, id -> id, int (numberIn $"/proc/{id}/status" "PPid:")
            | _ -> ()
    ]
    let rec below id =
        id
        :: [
            for child, parent in all do
                if parent = id then yield! below child
        ]
    below Environment.ProcessId
    |> List.sumBy (fun id -> numberIn $"/proc/{id}/status" "VmRSS:")
    |> fun size -> size / 1024L

/// Watches the memory while the work goes on.
let private watched (work: unit -> unit) =
    let before = memory ()
    let mutable most = before
    use ended = new ManualResetEventSlim()
    let watcher =
        Thread(
            (fun () ->
                while not (ended.Wait 50) do
                    most <- max most (memory ())),
            IsBackground = true
        )
    watcher.Start()
    work ()
    ended.Set()
    watcher.Join()
    printfn $"memory: {before} MB at first, {most} MB at most"

let private told (what: string) (times: float list) =
    let all = times |> List.map (fun time -> $"{time:F0}") |> String.concat " "
    let settled = List.skip (if what = "everything again" then times.Length / 2 else 0) times
    printfn $"{what}: {median settled:F0} ms ({all})"

let own (project: string) (edits: string) =
    Native.compiler |> Host.run |> orFail |> ignore
    let library = libraryOf project
    let sources = sourcesOf project
    watched (fun () ->
        use helpers = new Proving.Helpers(surroundings)
        let ask staying known sources =
            Proving.proveAgain staying known None surroundings project library sources
            |> Host.run
            |> orFail
            |> Result.defaultWith (Diagnostics.text >> failwith)
        let again () =
            let known = Proving.Known([], helpers = helpers)
            use staying = Proving.staying project known
            took (fun () -> ask staying known sources) |> snd
        printfn $"the first time: {again ():F0} ms"
        told "everything again" [ for _ in 1..times -> again () ]
        let known = Proving.Known([], helpers = helpers)
        use staying = Proving.staying project known
        ask staying known sources |> ignore
        told "one edit" [ for edited in editsIn edits sources -> took (fun () -> ask staying known edited) |> snd ])

/// The text of each part, by its name.
let private partTexts (program: string) =
    program.Split "\n// part " |> Array.skip 1 |> Array.map (fun text -> text.Split(" | ")[0], text) |> Map.ofArray

/// Only what is different is proved again, with everything that can get to it.
let private onlyChanged (before: Map<string, string>) (answer: Answer) (program: string) =
    let parts = partTexts program
    let isChanged name = before.TryFind name <> Some parts[name]
    let rec reached found =
        let next =
            answer.Parts
            |> Map.filter (fun _ part -> part.Uses |> List.exists (fun used -> Set.contains used found))
            |> Map.keys
            |> Set.ofSeq
            |> Set.union found
        if next = found then found else reached next
    let wanted = parts.Keys |> Seq.filter isChanged |> Set.ofSeq |> reached
    let mutable owner = ""
    let lines =
        program.Split '\n'
        |> Array.map (fun line ->
            if line.StartsWith("// part ", StringComparison.Ordinal) then owner <- line.Substring(8).Split(" | ")[0]
            let starts (mark: string) = line.StartsWith(mark + " ", StringComparison.Ordinal)
            match [ "ghost function"; "ghost predicate"; "lemma" ] |> List.tryFind starts with
            | Some mark when owner <> "" && not (wanted.Contains owner) ->
                mark + " {:verify false}" + line.Substring mark.Length
            | _ -> line)
    wanted.Count, String.Join("\n", lines)

let dafny (project: string) (edits: string) =
    Native.compiler |> Host.run |> orFail |> ignore
    let library = libraryOf project
    let sources = sourcesOf project
    let solver = Solver.findZ3 surroundings.Z3
    let folder = Directory.CreateTempSubdirectory "dotelm-measure-"
    let path = Path.Combine(folder.FullName, "Rules.dfy")
    let said (program: string) =
        File.WriteAllText(path, program)
        Dafny.said solver [] path
    watched (fun () ->
        let mutable first = None
        let asked program =
            let answer, time = took (fun () -> said program)
            if first.IsNone then first <- Some time
            answer
        let answer = ask (writtenOut project library sources) asked
        printfn $"the first time: {first.Value:F0} ms, and {answer.Rounds} rounds"
        told "everything again" [ for _ in 1..times -> took (fun () -> said answer.Program) |> snd ]
        let wish = String.Join(" ", "dafny" :: answer.Partial @ List.ofSeq answer.Without)
        let before = partTexts answer.Program
        let changes = [
            for edited in editsIn edits sources do
                let program, writing = took (fun () -> writtenOut project library edited wish)
                let count, less = onlyChanged before answer program
                let _, proving = took (fun () -> said less)
                count, writing, proving
        ]
        told "writing it out" [ for _, writing, _ in changes -> writing ]
        told "one edit" [ for _, _, proving in changes -> proving ]
        let counts = changes |> List.map (fun (count, _, _) -> string count) |> String.concat " "
        printfn $"functions proved again: {counts} of {answer.Parts.Count}")
    folder.Delete true
