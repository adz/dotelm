/// A checker that stays after `dotelm check`, so that the next one only does what an edit can touch. Each project has
/// its own, on a pipe of this user's. Its note has a name made from all that it depends on: a new version of the tool
/// or of a library never asks an old one.
module DotElm.Cli.Resident

open System
open System.IO
open System.Reflection
open Axial
open Axial.FileSystem
open Axial.Network
open Axial.Process
open DotElm.Cli.Host
open DotElm.Programs

/// How long it stays without a question.
let private Patience = TimeSpan.FromMinutes 10.

/// Begins the question of the small program in front of the tool. The folder of its tool comes after it. Who is not the
/// checker for that says nothing, and then the tool itself is started.
[<Literal>]
let private Quick = "quick "

/// Every other question is a word. What limits a line is what one text can hold.
let private longest = Int32.MaxValue

/// What a check says, in the order in which it says it.
type Said =
    | Text of string
    /// Among the errors, which another program does not read as the answer.
    | Aside of string
    | Code of int
    /// All is right so far, and the search for missing rules goes on after the command has ended.
    | Later

/// The first answer, and then the search for missing rules. What ends with a `Code` is all there is to say.
type Check = {
    First: unit -> Said list
    /// Goes on for as long as it is told to. None when it was cut short.
    More: (unit -> bool) -> Said list option
    /// What a search of the same program found before.
    Found: unit -> Said list option
}

let private isLast said =
    match said with
    | Code _
    | Later -> true
    | Text _
    | Aside _ -> false

let nameOf (key: byte array) = "dotelm-check-" + Convert.ToHexString(key).Substring(0, 24).ToLowerInvariant()

/// Without JSON, whose serializer alone takes .NET some 10 ms to load.
let private written said =
    match said with
    | Text words -> "T" + Talk.escaped words
    | Aside words -> "A" + Talk.escaped words
    | Code code -> "C" + string<int> code
    | Later -> "L"

let private read (line: string) =
    match line[0] with
    | 'T' -> Text(Told.plain (line.Substring 1))
    | 'A' -> Aside(Told.plain (line.Substring 1))
    | 'L' -> Later
    | _ -> Code(int (line.Substring 1))

/// Beside what is remembered: the name of the checker that runs and its process, so that nobody waits for one that is
/// not there. Without its own note a checker ends: the project is gone, its obj/ was deleted to begin from nothing, or
/// another took its place.
let noteOf (project: string) = Path.Combine(Path.GetFullPath project, "obj", "dotelm", "checker")

/// The pipe of the checker that left this note. No two share one: whoever ends takes the pipe away, also from another
/// that listens there.
let pipeOf (note: string) = note.Replace(' ', '-')

let private noteIn project : Flow<Host, 'problem, string> =
    FileSystem.readAllText (noteOf project) |> Flow.recover (fun _ -> Flow.succeed "")

/// A search that goes on: what was said before it, whether its program is still that of the files, and what it finds.
type private Search = { First: Said list; IsSame: unit -> bool; Ended: Deferred<NetworkError, Said list option> }

/// The questions so far, those that were dealt with, when the last one was, and the search that goes on.
type private Asked = { Begun: int ref; Done: int ref; Last: TimeSpan ref; Search: Search option ref }

/// Whether no other question waits while one is dealt with. Which of them came last says nothing: they are not always
/// served in that order.
let private isAlone (asked: Asked) = asked.Begun.Value - asked.Done.Value <= 1

/// What a command says when it ends before the search does.
let Searching = "Now looking for rules that are missing. Check again to see what was found.\n"

/// How long someone who asks waits for a search that goes on already. In a small project that is enough.
let private Moment = TimeSpan.FromSeconds 1.

/// Answers one question. Whoever asked can leave as soon as the first answer is known; the search goes on until someone
/// asks about another program. `isSame` says whether the files are still those that are searched.
let private answered (asked: Asked) (check: Check) (isSame: unit -> bool) everywhere say = flow {
    let! first = Flow.fromBlocking (fun _ -> check.First())
    do! say first
    if not (List.exists isLast first) then
        match (if everywhere then None else check.Found()) with
        | Some found -> do! say found
        | None ->
            if not everywhere then do! say [ Later ]
            let isOver = ref false
            let rec whileWanted () = flow {
                do! Flow.sleep (TimeSpan.FromMilliseconds 10.)
                let! goesOn = Flow.fromBlocking (fun _ -> isAlone asked || isSame ())
                if goesOn then return! whileWanted () else return None
            }
            let! ended = Deferred.make ()
            asked.Search.Value <- Some { First = first; IsSame = isSame; Ended = ended }
            let! more =
                Flow.fromBlocking (fun stop -> check.More(fun () -> not (stop.IsCancellationRequested || isOver.Value)))
                // A search ends after the step that it is in, which can take half a second. The next question does not
                // wait for that.
                |> Flow.disconnect
                |> Flow.race (whileWanted ())
                |> Flow.ensuring (Flow.sync (fun () -> isOver.Value <- true))
                |> Flow.onExit (fun exit ->
                    Flow.sync (fun () ->
                        asked.Search.Value <- None
                        let found =
                            match exit with
                            | Exit.Success found -> found
                            | Exit.Failure _ -> None
                        Deferred.succeedNow found ended |> ignore))
            if everywhere then do! say (Option.defaultValue [ Code 0 ] more)
}

/// What was said before this search, and what it finds, when that is soon.
let private told (search: Search) say = flow {
    do! say search.First
    let! found = Deferred.await search.Ended |> Flow.timeoutToOk Moment None
    do! say (Option.defaultValue [ Later ] found)
}

/// Says what is known of the program that is being searched, without disturbing that. False when it is another program.
let private toldMeanwhile (asked: Asked) say = flow {
    match asked.Search.Value with
    | None -> return false
    | Some search ->
        let! isSame = Flow.fromBlocking (fun _ -> search.IsSame())
        if isSame then do! told search say
        return isSame
}

/// Says what is known as soon as the search that goes on is that of this program, for a question that still waits for
/// its turn. Without this it would wait for the end of a search that began after it came. Who claims it, answers it.
let rec private toldWhileWaiting (asked: Asked) (isClaimed: unit -> bool) claim say = flow {
    let! search =
        match asked.Search.Value with
        | Some search ->
            Flow.fromBlocking (fun _ -> search.IsSame())
            |> Flow.map (fun isSame -> if isSame then Some search else None)
        | None -> Flow.succeed None
    match search with
    | Some search when claim () ->
        do! told search say
        return true
    | _ when isClaimed () -> return false
    | _ ->
        do! Flow.sleep (TimeSpan.FromMilliseconds 20.)
        return! toldWhileWaiting asked isClaimed claim say
}

/// Answers a question in its turn, or before that with what is known, when that is enough. `deal` answers it when it
/// can claim it.
let private inTurn (asked: Asked) everywhere (deal: (unit -> bool) -> Flow<Host, NetworkError, unit>) say = flow {
    let claims = ref 0
    let claim () = Threading.Interlocked.Exchange(claims, 1) = 0
    let! dealing = deal claim |> Flow.fork
    let! isTold =
        if everywhere then Flow.succeed false else toldWhileWaiting asked (fun () -> claims.Value = 1) claim say
    if isTold then do! Fiber.interrupt dealing |> Flow.ignore else do! Fiber.join dealing
}

/// Whether a checker with this name answers for the project.
let private isThere project (name: string) : Flow<Host, NetworkError, bool> = flow {
    let! note = noteIn project
    if note.StartsWith(name + " ") then
        return!
            Network.connect (Network.local (pipeOf note))
            |> Flow.map (fun _ -> true)
            |> Flow.scoped
            |> Flow.recover (fun _ -> Flow.succeed false)
    else
        return false
}

/// Takes the note away, unless another checker left its own in the meantime.
let private withoutNote project (note: string) : Flow<Host, NetworkError, unit> = flow {
    let! found = noteIn project
    if found = note then do! FileSystem.deleteFile (noteOf project) |> Flow.recover (fun _ -> Flow.succeed ())
}

/// Reads the question of one who connects, and answers it, unless it is for the checker of another tool. `deal` answers
/// in turn.
let private served (asked: Asked) (isFor: string -> bool) deal connection =
    flow {
        let! question = Network.readLine longest connection
        let isQuick = question |> Option.exists _.StartsWith(Quick)
        let! isOurs =
            match question with
            | Some question when isQuick -> Flow.fromBlocking (fun _ -> isFor (question.Substring Quick.Length))
            | _ -> Flow.succeed true
        match (if isOurs then question else None) with
        | Some question ->
            let inFull said =
                match said with
                | Later when isQuick -> [ Text Searching; Code 0 ]
                | _ -> [ said ]
            let say said =
                said
                |> List.collect inFull
                |> Flow.traverse (fun part -> Network.writeLine (written part) connection)
                |> Flow.map ignore
            let! isTold = if question = "all" then Flow.succeed false else toldMeanwhile asked say
            if isTold then
                let! now = Clock.elapsed
                asked.Last.Value <- now
            else
                do! inTurn asked (question = "all") (deal question say) say
        | None -> ()
    }
    // Someone who left does not need the rest.
    |> Flow.recover (fun (_: NetworkError) -> Flow.succeed ())

/// Stays until nobody has asked for a while or its note is gone. `check` is given whether to search everywhere, and
/// gives with a check whether the files are still the same. `isFor` says whether it still is the checker for this tool,
/// with the libraries and settings of now. The small program in front of the tool cannot work that out.
let private stayAlone
    project
    (name: string)
    (isFor: string -> bool)
    (check: bool -> Check * (unit -> bool))
    : Flow<Host, NetworkError, unit> =
    flow {
        let! turn = Semaphore.make 1
        let! begun = Clock.elapsed
        let asked = { Begun = ref 0; Done = ref 0; Last = ref begun; Search = ref None }
        let note = $"{name} {Environment.ProcessId}"
        let! listener = Network.listen (Network.local (pipeOf note))
        do!
            Files.writeAtomic (noteOf project) (Text.Encoding.UTF8.GetBytes note)
            |> Flow.recover (fun _ -> Flow.succeed ())
        let deal question say claim =
            Threading.Interlocked.Increment asked.Begun |> ignore
            flow {
                if claim () then
                    let everywhere = question = "all"
                    let! check, isSame = Flow.fromBlocking (fun _ -> check everywhere)
                    do! answered asked check isSame everywhere say
            }
            |> Semaphore.withPermit turn
            |> Flow.ensuring (
                flow {
                    let! now = Clock.elapsed
                    asked.Last.Value <- now
                    Threading.Interlocked.Increment asked.Done |> ignore
                }
            )
        let! server = Network.serve 100 (served asked isFor deal) listener |> Flow.fork
        // Whoever started it was told that the search goes on.
        let! _ = deal "new" (fun _ -> Flow.succeed ()) (fun () -> true) |> Flow.fork
        let isNeeded = ref true
        while isNeeded.Value do
            do! Flow.sleep (TimeSpan.FromSeconds 5.)
            let! found = noteIn project
            let! now = Clock.elapsed
            let isBusy = asked.Begun.Value <> asked.Done.Value
            isNeeded.Value <- found = note && (isBusy || now - asked.Last.Value < Patience)
        do! Fiber.interrupt server |> Flow.ignore
        do! withoutNote project note
    }
    |> Flow.scoped

/// The same, unless one with this name is there already. That one knows more than a new one.
let stay (project: string) (name: string) (isFor: string -> bool) (check: bool -> Check * (unit -> bool)) = flow {
    let! isThere = isThere project name
    if not isThere then do! stayAlone project name isFor check
}

/// Asks the checker of the project, when one with this name runs, and gives each thing it says to `say` at once. None
/// when there is no such checker, or when it was lost before it said how it ended.
let ask (project: string) (name: string) everywhere (say: Said -> unit) : Flow<Host, Never, int option> =
    let rec listen connection = flow {
        match! Network.readLine longest connection with
        | None -> return None
        | Some line ->
            let said = read line
            say said
            match said with
            | Code code -> return Some code
            | Later -> return Some 0
            | Text _
            | Aside _ -> return! listen connection
    }
    flow {
        let! note = noteIn project
        if not (note.StartsWith(name + " ")) then
            return None
        else
            let question = if everywhere then "all" else "new"
            return!
                flow {
                    let! connection = Network.connect (Network.local (pipeOf note))
                    do! Network.writeLine question connection
                    return! listen connection
                }
                |> Flow.scoped
                |> Flow.recover (fun _ -> Flow.succeed None)
    }

/// Whether a checker can stay. Only the tool itself can be started again, and no program that has it as a library.
let canStart = not (OperatingSystem.IsWindows()) && Assembly.GetEntryAssembly() = Assembly.GetExecutingAssembly()

/// Starts this command again as a checker that stays, and says whether that worked. It lets go of the input and output
/// that it is given, as someone may wait for those to close.
let start () : Flow<Host, Never, bool> =
    if not canStart then
        Flow.succeed false
    else
        let path, given = Environment.ProcessPath, Environment.GetCommandLineArgs() |> List.ofArray
        // The first of these is the assembly. `dotnet` needs it, and the program's own executable does not.
        let given = if Path.GetFileNameWithoutExtension path = "dotnet" then given else given.Tail
        let letGo = """trap '' HUP; exec "$0" "$@" </dev/null >/dev/null 2>&1"""
        Process.commandArgs "/bin/sh" ("-c" :: letGo :: path :: given @ [ "--stay" ])
        |> Process.launch
        |> Flow.map (fun () -> true)
        |> Flow.recover (fun _ -> Flow.succeed false)
