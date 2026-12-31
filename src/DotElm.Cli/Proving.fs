/// The rules of a project. The compiler in Elm says what to ask of the solver and which samples to run, and this does
/// it.
/// An answer of the solver depends on nothing but the question, so no question is asked twice.
module DotElm.Cli.Proving

open System
open System.Collections.Concurrent
open System.IO
open System.Reflection
open System.Runtime.Loader
open System.Security.Cryptography
open System.Text
open System.Text.RegularExpressions
open System.Threading
open Axial
open Axial.FileSystem
open DotElm
open DotElm.Assembling
open DotElm.Cli.Sources
open DotElm.Cli.Host
open DotElm.Programs

let private hashOf (text: string) = Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes text)).Substring(0, 32)

let private solverMemoryMegabytes = 512

/// What z3 is told to print after each answer. No answer has such a line.
let private endOfAnswer = "<<end>>"

let private startSolver path =
    let settings = {
        Program = path
        Arguments = [ "-in"; $"-memory:{solverMemoryMegabytes}" ]
        Environment = []
        Names = []
        // z3 keeps to its limit itself.
        MemoryBytes = None
        ReplyCharacters = Int32.MaxValue
        ErrorBytes = 1024L * 1024L
    }
    new Conversation(settings, lastLine = endOfAnswer)

/// How much of the work that a question may take is tried in the quick way first.
let private quickPart = 20L

let private workLimit = Regex @"^\(set-option :rlimit (\d+)\)$"

/// The settings that a question starts with, those of them that are only about it, and the question itself. The second
/// have a small part of the work it may take. There is nothing for a question without a limit.
let private quickly (script: string) =
    let lines = script.Split '\n'
    let settings = lines |> Array.takeWhile _.StartsWith("(set-", StringComparison.Ordinal)
    let isOwn (line: string) = line.Contains ":rlimit" || line.Contains ":timeout"
    let own, shared = settings |> Array.partition isOwn
    let work = own |> Array.map workLimit.Match |> Array.tryFind _.Success
    work
    |> Option.map (fun found ->
        let limit = $"(set-option :rlimit {Int64.Parse found.Groups[1].Value / quickPart})"
        String.concat "\n" shared, String.concat "\n" [ limit; yield! Array.skip settings.Length lines ])

/// Whether z3 only said that something can never be.
let private isProof (reply: string) =
    let said = reply.Split '\n' |> Array.filter (fun line -> line = "sat" || line = "unsat" || line = "unknown")
    said.Length > 0 && said |> Array.forall (fun line -> line = "unsat")

/// A z3 that stays running. Most of the time for an easy question went to starting z3, or to a reset, which makes it
/// build itself up again. It can also forget only the question, and is then ten times as fast. What it finds may then
/// depend on what it was asked before: another example, or none where the work it may take is nearly used up. So that
/// way only a proof counts, found with a small part of the work. Everything else is asked again after a reset, and an
/// answer depends on nothing but the question.
type internal Solver(path: string) =
    let running = startSolver path
    /// The settings it was given for the quick way, since the last reset.
    let mutable given: string option = None
    let ask (limit: int) (script: string) = running.Ask($"{script}\n(echo \"{endOfAnswer}\")", limit)
    let quick limit (shared: string, question: string) =
        let first = if given = Some shared then "" else $"(reset)\n{shared}\n"
        given <- Some shared
        match ask limit $"{first}(push)\n{question}\n(pop)" with
        | Ok reply when isProof reply -> Some reply
        | _ -> None
    member _.IsWell = running.IsWell
    member _.Ask(milliseconds: int, script: string) =
        // z3 keeps to its own time, so this one is only for a z3 that hangs.
        let limit = int (float milliseconds * Used.patience) + 100
        match quickly script |> Option.bind (quick limit) with
        | Some reply -> Ok reply
        | None ->
            given <- None
            ask limit $"(reset)\n{script}"
    interface IDisposable with
        member _.Dispose() = (running :> IDisposable).Dispose()

/// The programs that work for a check: solvers, and those that run rules. To start them takes longer than a small
/// check, so who makes many checks can let all of them have the same ones.
type Helpers(surroundings: Surroundings) =
    member val internal Solvers =
        new RuleRuns.Reused<Solver>((fun () -> new Solver(Solver.findZ3 surroundings.Z3)), _.IsWell)
    member val internal Workers = new RuleRuns.Workers(1000, surroundings)
    member internal _.AreFor(others: Surroundings) = surroundings = others
    interface IDisposable with
        member this.Dispose() =
            (this.Solvers :> IDisposable).Dispose()
            (this.Workers :> IDisposable).Dispose()

/// What the solver said before, by the question. Only what a run used is kept after it.
/// With `everySample`, rules are tried with all their samples, however long that takes. Tests ask for it, as the
/// answers say how many there were. The `helpers` are for checks with the same surroundings as theirs, and whoever made
/// them ends them. Without them each check has its own.
type Known(before: (string * string) seq, ?everySample: bool, ?helpers: Helpers) =
    let known = ConcurrentDictionary<string, string>()
    let used = ConcurrentDictionary<string, string>()
    let mutable found = 0
    do
        for question, answer in before do
            known[question] <- answer
    member _.Find(question: string, ask: unit -> string * bool) : string =
        let key = hashOf question
        match known.TryGetValue key with
        | true, answer ->
            used[key] <- answer
            Interlocked.Increment &found |> ignore
            answer
        | _ ->
            let answer, stands = ask ()
            if stands then
                known[key] <- answer
                used[key] <- answer
            answer
    /// Starts a new run, after which what the runs before used is only kept when it is used again.
    member _.Forget() = used.Clear()
    /// How many questions the solver did not have to answer.
    member _.Found = found
    member _.EverySample = defaultArg everySample false
    member internal _.HelpersFor surroundings = helpers |> Option.filter _.AreFor(surroundings)
    member _.Used: (string * string) list = [ for entry in used -> entry.Key, entry.Value ]

/// What z3 says about one question, and whether that will always be so.
let private solved (solvers: RuleRuns.Reused<Solver>) (path: string) (milliseconds: int) (script: string) =
    let solver = solvers.Take()
    let answer = solver.Ask(milliseconds, script)
    solvers.Give solver
    match answer with
    | Ok reply -> reply, true
    | Error Ended.NoReplyInTime -> "timeout", false
    | Error(Ended.NotStarted _) ->
        "failed z3 was not found at " + path + "; run scripts/restore-z3.sh or set DOTELM_Z3 to its path", false
    | Error(Ended.Stopped reason) -> "failed z3 failed: " + reason, false
    | Error Ended.TooMuchMemory -> "failed z3 used too much memory", false
    | Error Ended.TooMuchOutput
    | Error Ended.UnaskedLine -> "failed z3 printed more than an answer", false

/// A program with rules, in this process and in others.
type private Loaded = { Assembly: Assembly; Context: AssemblyLoadContext; Image: byte array }

let internal batchOf
    (limit: int64 option)
    (ask: int64 array array -> Result<RuleRuns.Batch, string>)
    (cases: int64 array array)
    =
    let started = Elapsed.live ()
    let rec go ran met together =
        if
            ran = cases.Length || (ran > 0 && limit |> Option.exists (fun limit -> Elapsed.live () - started > limit))
        then
            $"{ran} {met}"
        else
            match ask (Array.truncate together (Array.skip ran cases)) with
            | Error reason -> $"{ran} {met} unavailable {reason}"
            | Ok batch ->
                let ran, met = ran + batch.Ran, met + batch.Met
                match batch.Failure with
                | Some reason -> $"{ran} {met} failed {reason}"
                | None -> go ran met (min 256 (together * 2))
    go 0 0 1

/// The answers to what the compiler asks about a project. `others` answers what is not about rules.
type private Answering
    (
        solver: string,
        known: Known,
        imageOf: string -> byte array,
        others: string -> string -> string,
        surroundings: Surroundings
    ) =
    let programs = ConcurrentDictionary<string, Loaded>()
    let shared = known.HelpersFor surroundings
    let helpers = shared |> Option.defaultWith (fun () -> new Helpers(surroundings))
    /// Programs are loaded side by side, so each number is given out once and not taken from how many there are.
    let mutable numbers = 0
    let load (text: string) =
        try
            let image = imageOf text
            let context = new AssemblyLoadContext("checks", true)
            use stream = new MemoryStream(image)
            let assembly = context.LoadFromStream stream
            let program = assembly.GetType("Image").GetConstructor(Type.EmptyTypes).Invoke([||]) :?> ElmImage
            program.Start()
            let number = string (Interlocked.Increment &numbers)
            programs[number] <- { Assembly = assembly; Context = context; Image = image }
            number
        with error ->
            "failed " + error.Message
    let run (program: string) (name: string) isApart (limit: int) (cases: string) =
        let loaded = programs[program]
        let cases =
            cases.Split ';'
            |> Array.map (fun case -> if case = "" then [||] else case.Split ',' |> Array.map Int64.Parse)
        let limit = if known.EverySample then None else Some(int64 limit)
        let home, rule = name.Substring(0, name.LastIndexOf '.'), name.Substring(name.LastIndexOf '.' + 1)
        if isApart then
            helpers.Workers.With loaded.Image (fun worker ->
                batchOf limit (RuleRuns.Client(worker, rule, 1000).AttemptMany) cases)
        else
            // A value of the program is made when it is first asked for, and only one thread may be making it.
            lock loaded.Assembly (fun () -> batchOf limit (RuleRuns.runHere loaded.Assembly home rule >> Ok) cases)
    member _.Answer(question: string) =
        let words = question.Split(' ', 3)
        match words[0] with
        | "solve" ->
            let script = Told.plain words[2]
            known.Find(script, fun () -> solved helpers.Solvers solver (int words[1]) script)
        | "pause" -> ""
        | "load" -> load (Told.plain (question.Substring 5))
        | "run" ->
            let words = question.Split(' ', 6)
            run words[1] words[2] (words[3] = "apart") (int words[4]) words[5]
        | other -> others other (Told.plain (question.Substring(other.Length + 1)))
    interface IDisposable with
        member _.Dispose() =
            if shared.IsNone then (helpers :> IDisposable).Dispose()
            for loaded in programs.Values do
                loaded.Context.Unload()

/// One line of the compiler's last word about rules.
let answerOf (line: string) : Checks.Answer =
    let fields = line.Split '\t'
    let name (text: string) : GlobalName =
        let words = text.Split(' ', 3)
        { Module = { Package = words[0]; Name = List.ofArray (words[1].Split '.') }; Name = words[2] }
    let optional read text = if text = "" then None else Some(read (Told.plain text))
    let property = name fields[1]
    {
        Property = property
        Verdict =
            match fields[2] with
            | "proved" -> Checks.Verdict.Proved
            | "refuted" -> Checks.Verdict.Refuted
            | "refused" -> Checks.Verdict.Refused
            | _ -> Checks.Verdict.Unknown
        Counterexample = optional id fields[18]
        Samples = int fields[14]
        Met = int fields[15]
        Bound = optional int fields[16]
        Reason = optional id fields[17]
        Lemmas = [
            if fields[19] <> "" then
                for text in fields[19].Split ';' do
                    name text
        ]
        StandsAlone = false
        Diagnostic = {
            Id = $"{Told.plain fields[4]}:{fields[5]}:{fields[3]}:{property.Name}"
            Code = fields[3]
            Path = Told.plain fields[4]
            Range = Told.range (List.ofArray fields[5..10])
            Expected = Told.plain fields[11]
            Found = Told.plain fields[12]
            Hint = Told.plain fields[13]
            Related = []
        }
    }

/// Ends the work soon after `go` no longer says that it may go on, also while the compiler is thinking and asks
/// nothing.
let whileAllowed (go: unit -> bool) (work: Flow<Host, string, 'result>) : Flow<Host, string, 'result> =
    let rec watch () = flow {
        do! Flow.sleep (TimeSpan.FromMilliseconds 25.)
        let! goesOn = Flow.fromBlocking (fun _ -> go ())
        if goesOn then return! watch () else return! Flow.fail "It was stopped."
    }
    work |> Flow.race (watch ())

/// Lets `talk` have a conversation with the compiler about a project, for as long as `go` says so, and answers what it
/// asks. `others` makes the answers to what is not about rules, given how to make a program of its text.
let private answered
    (known: Known)
    (go: unit -> bool)
    (surroundings: Surroundings)
    (library: Native.Own)
    (sources: SourceFile list)
    (others: (string -> byte array) -> string -> string -> string)
    (talk: Staying.Answering -> Flow<Host, string, 'result>)
    =
    let mutable answering: Answering option = None
    let answer assemblies (questions: string list) = flow {
        let asked =
            match answering with
            | Some asked -> asked
            | None ->
                let imageOf = Assembled.image id "PropertyChecks" library.Folders assemblies sources
                let solver = Solver.findZ3 surroundings.Z3
                let made = new Answering(solver, known, imageOf, others imageOf, surroundings)
                answering <- Some made
                made
        if go () then
            let atOnce = OwnThreads.perProcessor surroundings id
            return questions |> List.toArray |> OwnThreads.map atOnce asked.Answer |> List.ofArray
        else
            return! Flow.fail "It was stopped."
    }
    talk answer
    |> Flow.ensuring (Flow.sync (fun () -> answering |> Option.iter (fun asked -> (asked :> IDisposable).Dispose())))

/// The compiler's last word in such a conversation, from a compiler of its own.
let conversation known go surroundings project library sources texts wanted others : Flow<Host, string, string> =
    Native.talk project library Project.Part.Everything texts wanted
    |> answered known go surroundings library sources others

let private onlyRules _ (what: string) (_: string) = "failed nobody knows what this asks: " + what

/// The answers about rules in the compiler's last word, and what comes after them, or the errors in the project.
let private report (known: Known) before (surroundings: Surroundings) (text: string) =
    if text.StartsWith("error\t", StringComparison.Ordinal) then
        Error(Told.read text)
    else
        let lines = text.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
        let answers, rest = lines |> List.partition _.StartsWith("answer\t", StringComparison.Ordinal)
        let report: Checks.Report = {
            Answers = List.map answerOf answers
            Replayed = 0
            Reused = known.Found - before
            Notice = Solver.missingNotice (Solver.findZ3 surroundings.Z3)
        }
        Ok(report, rest)

/// Every rule of a project and whether it holds, or the errors in it.
let prove
    (known: Known)
    surroundings
    project
    library
    sources
    : Flow<Host, string, Result<Checks.Report, Diagnostic list>> =
    let before = known.Found
    conversation known (fun () -> true) surroundings project library sources [] "prove" onlyRules
    |> Flow.map (report known before surroundings >> Result.map fst)

/// The same, with what was tried for what is named: a definition, or one of its rules.
let explain
    surroundings
    project
    library
    sources
    (wanted: string)
    : Flow<Host, string, Result<Checks.Report * Why.Condition list, Diagnostic list>> =
    let known = Known []
    let notes = ConcurrentQueue<Why.Condition>()
    let others _ (what: string) (text: string) =
        if what = "tell" then
            notes.Enqueue(Why.noteOf text)
            ""
        else
            "failed nobody knows what this asks: " + what
    let wish = "prove --why=" + wanted.Replace(" ", "%20")
    conversation known (fun () -> true) surroundings project library sources [] wish others
    |> Flow.map (
        report known 0 surroundings
        >> Result.map (fun (report, _) ->
            let about = report.Answers |> List.filter (fun answer -> Why.isAbout wanted answer.Property)
            let report = { report with Answers = about }
            report, notes |> List.ofSeq |> Why.together |> Why.worthTelling report)
    )

/// The compiler that stays for whoever proves the rules of a project again and again. It asks nothing about what
/// an edit cannot matter to, so what is known counts as used for as long as it stays.
let staying project (known: Known) = new Staying.Staying(project, Staying.ForRules, known.Forget)

/// Those tests that an edit can matter to, as `testsAgain` in the compiler gives them. `Also` has the names of those
/// that are wanted whatever was edited.
type TestsAgain = { Also: string list; Tell: string -> unit }

/// The same as `prove`, from that one. It tells the tests before it proves anything, or not at all when all are needed.
let proveAgain
    (staying: Staying.Staying)
    (known: Known)
    (tests: TestsAgain option)
    surroundings
    project
    library
    (sources: SourceFile list)
    : Flow<Host, string, Result<Checks.Report, Diagnostic list>> =
    flow {
        let before = known.Found
        let texts = [ for source in sources -> source.Path, source.Text ]
        let wanted =
            match tests with
            | Some tests -> String.concat " " ("prove" :: "tests" :: tests.Also)
            | None -> "prove"
        let others imageOf what text =
            match tests with
            | Some tests when what = "tests-again" ->
                tests.Tell text
                ""
            | _ -> onlyRules imageOf what text
        match!
            (fun answer -> staying.TryAsk(library, texts, wanted, answer))
            |> answered known (fun () -> true) surroundings library sources others
        with
        | Some text -> return report known before surroundings text |> Result.map fst
        | None -> return! prove known surroundings project library sources
    }

/// What to read about the rules after a change, and the rules as they are now, for the next review.
type Review = { Text: string; Rules: string }

/// The same with a review: `earlier` is what an earlier one gave as its rules, and `title` says what that was.
let review
    surroundings
    project
    library
    sources
    (title: string)
    (earlier: string)
    : Flow<Host, string, Result<Checks.Report * Review, Diagnostic list>> =
    let known = Known []
    let texts = [ "review-title", title; "earlier-rules", earlier ]
    conversation known (fun () -> true) surroundings project library sources texts "prove --review" onlyRules
    |> Flow.map (
        report known 0 surroundings
        >> Result.map (fun (report, rest) ->
            let words = (List.exactlyOne rest).Split '\t'
            report, { Text = Told.plain words[1]; Rules = Told.plain words[2] })
    )
