/// Runs the public Elm test suite through dotelm, and compares what differs with the list of what is known to.
module ElmSuite.Program

open System
open System.IO
open System.Threading
open System.Threading.Tasks
open ElmSuite.Expected
open ElmSuite.Differences

/// A program of the suite and the folder of its group, which has the elm.json.
type private Found = { Folder: string; Test: Test }

/// As long as the suite gives it.
let private limit = TimeSpan.FromSeconds 60.

let private testsIn (suite: string) = [
    for folder in Directory.GetDirectories(Path.Combine(suite, "tests")) |> Array.sort do
        for path in Directory.GetFiles(Path.Combine(folder, "src"), "*.elm") |> Array.sort do
            let name = $"{Path.GetFileName folder}/{Path.GetFileNameWithoutExtension path}"
            match Expected.read name (File.ReadAllText path) with
            | Some test -> { Folder = folder; Test = test }
            | None -> ()
]

let private outcome dotelm found = task {
    let! answer = Dotelm.run dotelm limit found.Folder found.Test
    return found.Test.Name, judge found.Test answer
}

let private sideBySide dotelm (tests: Found list) =
    let outcomes = Array.zeroCreate tests.Length
    let atOnce = ParallelOptions(MaxDegreeOfParallelism = Environment.ProcessorCount)
    let runOne (index: int, found: Found) (_: CancellationToken) =
        ValueTask(
            task {
                let! outcome = outcome dotelm found
                outcomes[index] <- outcome
            }
            : Task
        )
    Parallel.ForEachAsync(List.indexed tests, atOnce, runOne).GetAwaiter().GetResult()
    List.ofArray outcomes

/// Some programs watch the clock, so a busy computer can change what they do. What is not as the list says runs once
/// more, alone, unless it is so much that something else is wrong.
let private runAll dotelm listed (tests: Found list) =
    let isWrong outcome = not (wrong listed (fst outcome :: List.map _.Name listed) [ outcome ]).IsEmpty
    let outcomes = sideBySide dotelm tests
    let again = outcomes |> List.filter isWrong |> List.length <= 20
    [
        for found, before in List.zip tests outcomes do
            if again && isWrong before then (outcome dotelm found).Result else before
    ]

let private counts (listed: Listed list) (outcomes: (string * Outcome) list) =
    let reasons = listed |> List.map (fun one -> one.Name, one.Reason) |> Map.ofList
    let asExpected = outcomes |> List.filter (fun (_, outcome) -> outcome = AsExpected) |> List.length
    printfn $"{asExpected} of {outcomes.Length} programs do what the suite expects."
    let hosts =
        outcomes
        |> List.choose (fun (_, outcome) ->
            match outcome with
            | NeedsHost what -> Some what
            | _ -> None)
    for what, those in List.countBy id hosts do
        printfn $"{those} need {what}, which dotelm leaves to a host."
    let differ =
        outcomes
        |> List.choose (fun (name, outcome) ->
            match outcome with
            | Differs _ -> Some name
            | _ -> None)
    printfn $"{differ.Length} differ:"
    for reason, those in differ |> List.countBy (fun name -> Map.tryFind name reasons |> Option.defaultValue "New") do
        printfn $"%5d{those}  {reason}"

let private compare dotelm suite list (wanted: string) =
    let listed = Differences.read (File.ReadAllText list)
    let all = testsIn suite
    let outcomes = all |> List.filter (fun found -> found.Test.Name.Contains wanted) |> runAll dotelm listed
    if outcomes.IsEmpty then failwith $"No program of the suite has '{wanted}' in its name."
    counts listed outcomes
    match wrong listed (all |> List.map _.Test.Name) outcomes with
    | [] -> 0
    | problems ->
        printfn $"\nNot as {list} says:\n"
        for problem in problems do
            printfn $"{problem}\n"
        1

[<EntryPoint>]
let main arguments =
    try
        match List.ofArray arguments with
        | [ "--self-test" ] ->
            SelfTest.run ()
            0
        | [ dotelm; suite; list ] -> compare dotelm suite list ""
        | [ dotelm; suite; list; wanted ] -> compare dotelm suite list wanted
        | _ ->
            eprintfn "Usage: ElmSuite DOTELM SUITE LIST [PART-OF-A-NAME] | --self-test. scripts/elm-suite.sh runs it."
            2
    with error ->
        eprintfn $"{error.Message}"
        1
