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
            (Proving.Known [])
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
    let first = look sources 200 217
    let others = [ for number in 1..40_000 -> string (1_000_000_000_000L + int64 number) ]
    let again = lookBeyond (Set.union first.Searched (Set.ofList others)) sources 200 217
    let missed (found: Missing.Found) =
        found.Changes |> List.filter (fun change -> change.Outcome = Missing.Missed) |> List.length
    Assert.Equal(missed first, missed again)
    Assert.InRange(again.Changes.Length, 1, first.Changes.Length - 1)

[<Fact>]
let ``a caught change tells for what it was caught, and an invalid one why`` () =
    let found = look (fixtureSources "sample") 200 217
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
    let found = look (fixtureSources "sample") 200 217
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

let private queue =
    source
        "Queue"
        """module Queue exposing (Action(..), Event(..), State(..), next, nobodyIsForgotten)
type State = Idle | Holding Int
type Event = Asked Int | Ready | Gone Int
type Action = Answer Int | Refuse Int | Log
next : Event -> State -> ( State, List Action )
next event state =
    case ( event, state ) of
        ( Asked who, Idle ) -> ( Holding who, [ Log ] )
        ( Asked who, _ ) -> ( state, [ Refuse who ] )
        ( Ready, Holding who ) -> ( Idle, [ Answer who, Log ] )
        ( Gone gone, Holding who ) -> if gone == who then ( Idle, [] ) else ( state, [] )
        _ -> ( state, [] )
nobodyIsForgotten : Int -> Event -> State -> Bool
nobodyIsForgotten who event state =
    let
        ( after, actions ) = next event state
    in
    if event == Gone who then
        waiting who after == 0 && ended who actions == 0
    else
        waiting who state + asks who event == waiting who after + ended who actions
waiting : Int -> State -> Int
waiting who state =
    case state of
        Idle -> 0
        Holding held -> one (held == who)
asks : Int -> Event -> Int
asks who event =
    case event of
        Asked new -> one (new == who)
        _ -> 0
ended : Int -> List Action -> Int
ended who actions =
    case actions of
        [] -> 0
        action :: rest -> ends who action + ended who rest
ends : Int -> Action -> Int
ends who action =
    case action of
        Answer answered -> one (answered == who)
        Refuse refused -> one (refused == who)
        Log -> 0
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
