module DotElm.Tests.MutationTests

open System.IO
open System.Text.Json
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open Xunit

let private settingsOf count seed : Missing.Settings = { Count = count; Seed = seed }

let private withProject (sources: SourceFile list) (action: string -> 'answer) =
    let folder = Directory.CreateTempSubdirectory("dotelm-missing-")
    try
        for source in sources do
            let path = Path.Combine(folder.FullName, source.Path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, source.Text)
        action folder.FullName
    finally
        folder.Delete true

let private lookBeyond (searched: Set<string>) (sources: SourceFile list) (count: int) (seed: int) : Missing.Found =
    withProject sources (fun folder ->
        quickCompiler.Force() |> ignore
        let assemblies = typeof<DotElm.Core.Order>.Assembly :: DotElm.Cli.Libraries.officialCode
        Missing.look
            (Proofs.known ())
            (fun () -> true)
            folder
            own
            assemblies
            sources
            (TestSurroundings.current ())
            (settingsOf count seed)
            searched
        |> DotElm.Cli.Host.run
        |> Result.defaultWith failwith)

let private look sources count seed = lookBeyond Set.empty sources count seed

let private fixtureSources (name: string) =
    let folder = Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "mutation", name)
    Directory.GetFiles(folder, "*.elm", SearchOption.AllDirectories)
    |> Array.sort
    |> Array.map (fun path -> { moduleOf (File.ReadAllText path) with Path = Path.GetRelativePath(folder, path) })
    |> List.ofArray

/// What the search finds in the sample. The tests that look at it share one search, because that is slow.
let private sampleFound = lazy (look (fixtureSources "sample") 200 217)

let private invoke arguments =
    let code, output, errors = Screen.capture (fun () -> Program.main (List.toArray arguments))
    code, output, errors

/// Several changes are tried at the same time, each as a program of its own.
[<Fact>]
let ``each change gets the answer about its own program`` () =
    let names = [ for index in 0..7 -> $"x{index}" ]
    let exposed = String.concat ", " names
    let values =
        names |> List.mapi (fun index name -> $"\n\n{name} : Int\n{name} =\n    {index * 10 + 5}\n") |> String.concat ""
    let numbers =
        moduleOf (
            $"module Numbers exposing ({exposed}, same)\n" + values + "\n\nsame : Int -> Bool\nsame n =\n    n == n\n"
        )
    let found = look [ numbers ] 200 217
    for name in names do
        let own = found.Changes |> List.filter (fun change -> change.Detail = $"differs for Numbers.{name}")
        Assert.Equal<string list>([ "literal-bound"; "literal-bound" ], own |> List.map _.Kind)
    // These are always true as well.
    for change in found.Changes do
        if change.Before = "n == n" && List.contains change.After [ "n <= n"; "n >= n" ] then
            Assert.Equal(Missing.PossiblyEquivalent, change.Outcome)

/// What someone reads: which rule noticed a change and for what, and one line for each change and each reason.
/// Only functions with a change that nothing noticed are searched again. What was searched before can be more than one
/// argument of a program can hold: 100,000 lines have more than 20,000 parts.
[<Fact>]
let ``what was searched before gets no changes, however much it is`` () =
    let sources = fixtureSources "sample"
    let first = sampleFound.Value
    let others = [ for number in 1..40_000 -> string (1_000_000_000_000L + int64 number) ]
    let again = lookBeyond (Set.union first.Searched (Set.ofList others)) sources 200 217
    let missed (found: Missing.Found) =
        found.Changes |> List.filter (fun change -> change.Outcome = Missing.Missed) |> List.length
    Assert.Equal(missed first, missed again)
    Assert.InRange(again.Changes.Length, 1, first.Changes.Length - 1)

[<Fact>]
let ``a caught change tells for what it was caught, and an invalid one why`` () =
    let found = sampleFound.Value
    let lines = (Missing.text (settingsOf 200 217) found).Split '\n'
    let after (part: string) = [
        for line, next in Array.pairwise lines do
            if line.Contains(part, System.StringComparison.Ordinal) then next
    ]
    let caught = after "caught: a condition fails"
    Assert.NotEmpty caught
    Assert.All(caught, fun line -> Assert.Matches(@"^  [A-Z][\w.]*\.\S+ fails for \S", line))
    let invalid = lines |> Array.filter _.Contains(": invalid: ")
    Assert.NotEmpty invalid
    Assert.All(invalid, fun line -> Assert.Matches(@"`: invalid: [A-Z]\d{3}: expected .+; found .+", line))
    // Before the totals there is nothing but changes, each with its place, and what belongs to one.
    let changes = lines |> Array.skip 1 |> Array.takeWhile (fun line -> not (line.StartsWith "By "))
    Assert.All(changes, fun line -> Assert.Matches(@"^(  \S|\S+\.elm:\d+:\d+: )", line))

[<Fact>]
let ``changes cover conditions and every required mutation kind`` () =
    let found = sampleFound.Value
    let kinds = found.Changes |> List.map _.Kind |> Set.ofList
    for kind in
        [
            "comparison"
            "literal-bound"
            "boolean-swap"
            "drop-conjunct"
            "add-conjunct"
            "arithmetic-swap"
            "arithmetic-bound"
            "branch-swap"
            "argument-swap"
            "case-result"
            "remove-guard"
            "record-field"
            "remove-error-check"
        ] do
        Assert.True(Set.contains kind kinds, "Missing mutation kind: " + kind)
    let snippets = found.Changes |> List.collect (fun change -> [ change.Before; change.After ])
    Assert.Contains("result > 0", snippets)
    Assert.Contains("count > 0", snippets)

/// A rule that was not proved before the change says as little after it, and must not hide what nothing notices.
[<Fact>]
let ``a rule that is not proved does not hide the changes that nothing notices`` () =
    let report =
        look
            [
                source
                    "Open"
                    """module Open exposing (hard, capped)
hard : Int -> Int
hard n =
    ensures result == n ^ 1
    n
capped : Int -> Int
capped n =
    if n > 10 then 10 else n"""
            ]
            20
            217
    let ofCapped = report.Changes |> List.filter (fun change -> change.Line = 8)
    Assert.Contains(ofCapped, fun change -> change.Outcome = Missing.Missed)
    Assert.DoesNotContain(ofCapped, fun change -> change.Outcome = Missing.SurvivedUnknown)

/// Its rule counts through a list, which only a full proof can decide.
let private queue =
    source
        "Queue"
        """module Queue exposing (Event(..), State(..), next, nobodyIsForgotten)
type State = Idle | Holding Int
type Event = Ready | Gone Int
next : Event -> State -> ( State, List Int )
next event state =
    case ( event, state ) of
        ( Ready, Holding who ) -> ( Idle, [ who ] )
        ( Gone gone, Holding who ) -> if gone == who then ( Idle, [] ) else ( state, [] )
        _ -> ( state, [] )
nobodyIsForgotten : Int -> Event -> State -> Bool
nobodyIsForgotten who event state =
    let
        ( after, answered ) = next event state
    in
    if event == Gone who then
        waiting who after == 0
    else
        waiting who state == waiting who after + times who answered
waiting : Int -> State -> Int
waiting who state =
    case state of
        Idle -> 0
        Holding held -> one (held == who)
times : Int -> List Int -> Int
times who answered =
    case answered of
        [] -> 0
        first :: rest -> one (first == who) + times who rest
one : Bool -> Int
one yes = if yes then 1 else 0"""

/// What a full proof decides still notices changes, since there is only one way to prove.
[<Fact>]
let ``a rule that a full proof decides still notices changes`` () =
    let report = look [ { queue with Path = "checks/Queue.elm" } ] 200 217
    // Whoever hangs up would be kept waiting, which the rule forbids.
    let kept = report.Changes |> List.filter (fun change -> change.After = "(gone == who) && False")
    Assert.NotEmpty kept
    Assert.All(kept, fun change -> Assert.Equal(Missing.Killed, change.Outcome))

[<Fact>]
let ``changed results that satisfy weak conditions are missed rather than equivalent`` () =
    let settings = settingsOf 20 217
    let report =
        look
            [
                source
                    "Weak"
                    """module Weak exposing (value)
value : Int
value =
    ensures result >= 0
    1"""
            ]
            20
            217
    let missed = report.Changes |> List.filter (fun change -> change.Outcome = Missing.Missed)
    Assert.NotEmpty missed
    Assert.Contains("conditions too weak", Missing.text settings report)

/// The changes to the code of a module that nothing notices, as what was there and what came for it, and those that may
/// do the same. Changes to its conditions are left out.
let private unnoticed name (text: string) =
    let report = look [ source name text ] 200 217
    let lines = text.Split '\n'
    let having outcome =
        report.Changes
        |> List.filter (fun change -> change.Outcome = outcome && not (lines[change.Line - 1].Contains "ensures"))
        |> List.map (fun change -> change.Before, change.After, change.Detail)
    having Missing.Missed, having Missing.PossiblyEquivalent

/// A level inside its range, the switch off and the one state where it matters have to meet.
[<Fact>]
let ``a change that only a mix of inputs shows is told with that mix`` () =
    let missed, same =
        unnoticed
            "Tank"
            """module Tank exposing (Phase(..), scan)
type Phase = Idle | Draining
type alias Inputs = { level : Int, tooFull : Bool }
scan : Inputs -> Phase -> ( Phase, Bool )
scan inputs phase =
    returns ( next, isOpen )
    ensures not isOpen || next == Draining
    if inputs.level < 0 || inputs.level > 100 || inputs.tooFull then
        ( Idle, False )
    else
        case phase of
            Idle -> ( Idle, False )
            Draining ->
                if inputs.level <= 5 then
                    ( Idle, False )
                else
                    ( Draining, True )"""
    let stopped =
        missed
        |> List.filter (fun (before, after, _) -> before.StartsWith "if inputs.level <= 5" && after = "( Idle, False )")
    let _, _, detail = Assert.Single stopped
    Assert.Matches(@"^differs for Tank\.scan \{ level = \d+, tooFull = False \} Draining$", detail)
    // A level of 5 or less stops it in any case, so changes to `inputs.level < 0` do the same.
    for part in [ "5"; "100"; "inputs.level <= 5" ] do
        Assert.DoesNotContain(same, fun (before, _, _) -> before = part)

[<Fact>]
let ``changes to two ranges, two switches and a state are told when they matter, and only then`` () =
    let missed, same =
        unnoticed
            "Pump"
            """module Pump exposing (Mode(..), flow)
type Mode = Off | Filling | Rinsing
flow : Int -> Int -> Bool -> Bool -> Mode -> Int
flow level heat isOpen isLocked mode =
    ensures result >= 0
    if level < 2000 || level > 2040 || isLocked then
        0
    else if heat > 310 && heat < 330 && isOpen then
        case mode of
            Off -> 0
            Filling -> if level < 2020 then 7 else 3
            Rinsing -> 2
    else
        0"""
    Assert.Empty same
    for part in [ "2000"; "2040"; "310"; "330"; "2020"; "7"; "3"; "2" ] do
        Assert.Equal(2, missed |> List.filter (fun (before, _, _) -> before = part) |> List.length)

/// Both versions are in one program, which has each named record once.
[<Fact>]
let ``a change to a module that names a record is told when it matters`` () =
    let missed, same =
        unnoticed
            "Valve"
            """module Valve exposing (Outputs, safe, scan)
type alias Outputs = { inlet : Bool, alarm : Bool }
safe : Outputs
safe = { inlet = False, alarm = False }
scan : Int -> Outputs
scan level =
    ensures not result.inlet || not result.alarm
    if level < 80 then { safe | inlet = True } else safe"""
    Assert.Empty same
    Assert.Contains(
        missed,
        fun (before, after, detail) -> before = "80" && after = "81" && detail = "differs for Valve.scan 80"
    )

/// The solver finds what no choice of numbers would, and no change is told that does the same.
[<Fact>]
let ``the solver finds the one input that differs, and none where there is none`` () =
    let missed, same =
        unnoticed
            "Solved"
            """module Solved exposing (larger, secret)
secret : Int -> Int -> Int
secret one other =
    ensures result >= 0
    if one - 7 * other == 86028125 && one + other == 104395301 then 1 else 0
larger : Int -> Int -> Int
larger one other =
    ensures True
    if one < other then other + 1 else one + 1"""
    let places = missed |> List.map (fun (before, _, detail) -> before, detail)
    Assert.Contains(("86028125", "differs for Solved.secret 102099404 2295897"), places)
    // Both are one number when they are equal. The largest number faults before and after the change.
    Assert.Contains(same, fun (before, after, _) -> before = "one < other" && after = "one <= other")
    Assert.DoesNotContain(missed, fun (before, after, _) -> before = "one < other" && after = "one <= other")
    Assert.All(missed, fun (_, _, detail: string) -> Assert.DoesNotContain("$", detail))

/// `over` can't be called with a negative number, and nobody else can call `raw`.
[<Fact>]
let ``a difference is only told for a value that a program can make`` () =
    let missed, same =
        unnoticed
            "Marks"
            """module Marks exposing (Marks, first, none, over)
type Marks = None | Mark Int Marks
none : Marks
none = None
over : Int -> Marks -> Marks
over number marks =
    requires number > 0
    raw number marks
raw : Int -> Marks -> Marks
raw number marks = Mark number marks
first : Marks -> Int
first marks =
    case marks of
        None -> 20
        Mark number _ -> if number < 0 then 555 else number"""
    Assert.Equal(2, same |> List.filter (fun (before, _, _) -> before = "555") |> List.length)
    Assert.Equal(2, missed |> List.filter (fun (before, _, _) -> before = "20") |> List.length)
    Assert.All(missed, fun (_, _, detail: string) -> Assert.DoesNotContain("Marks.raw", detail))

[<Fact>]
let ``missing text and json report the same changes and failures`` () =
    let sources = [
        source
            "Weak"
            """module Weak exposing (value)
value : Int
value =
    ensures result >= 0
    1"""
    ]
    let settings = settingsOf 20 217
    let found = look sources 20 217
    let text = Missing.text settings found
    Assert.Contains("conditions too weak", text)
    use json = JsonDocument.Parse(Missing.json settings found)
    let root = json.RootElement
    Assert.Equal(2, root.GetProperty("version").GetInt32())
    Assert.Equal(217, root.GetProperty("seed").GetInt32())
    Assert.Equal(20, root.GetProperty("requested").GetInt32())
    let changes = [ for item in root.GetProperty("changes").EnumerateArray() -> item ]
    Assert.Equal(found.Changes.Length, changes.Length)
    let valid = found.Changes |> List.filter (fun change -> change.Outcome <> Missing.Invalid) |> List.length
    Assert.Equal(valid, root.GetProperty("valid").GetInt32())
    for item in changes do
        Assert.True(item.TryGetProperty("outcome") |> fst)
        Assert.True(item.TryGetProperty("detail") |> fst)
        Assert.EndsWith(".elm", item.GetProperty("path").GetString())
        Assert.True((item.GetProperty("line").GetInt32() > 0))
        Assert.NotEqual<string>(item.GetProperty("before").GetString(), item.GetProperty("after").GetString())

[<Fact>]
let ``mutation options reject counts outside the work bound`` () =
    let project = Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "mutation", "ticket")
    for count in [ 0; 2001 ] do
        let code, output, errors = invoke [ "mutate"; "--project"; project; "--count"; string count; "--seed"; "217" ]
        Assert.Equal(2, code)
        Assert.Contains("Mutation count must be between 1 and 2000.", errors + output)

[<Fact>]
let ``the mutate command reports every change with its place, before and after`` () =
    let project = Path.Combine(__SOURCE_DIRECTORY__, "fixtures", "mutation", "ticket")
    let code, output, errors = invoke [ "mutate"; "--project"; project; "--count"; "8"; "--format"; "json" ]
    Assert.True((code = 0), errors + output)
    use document = JsonDocument.Parse output
    let report = document.RootElement
    Assert.Equal(2, report.GetProperty("version").GetInt32())
    Assert.Equal(8, report.GetProperty("valid").GetInt32())
    let changes = [ for item in report.GetProperty("changes").EnumerateArray() -> item ]
    Assert.Equal(8, changes.Length)
    for change in changes do
        Assert.EndsWith(".elm", change.GetProperty("path").GetString())
        Assert.True((change.GetProperty("line").GetInt32() > 0))
        Assert.NotEqual<string>(change.GetProperty("before").GetString(), change.GetProperty("after").GetString())
        Assert.False(change.GetProperty("outcome").GetString() = "")
        Assert.True(change.TryGetProperty("detail") |> fst)
