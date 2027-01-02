/// Runs one program of the suite with the command `dotelm`, as anybody would.
module ElmSuite.Dotelm

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open System.Threading.Tasks
open ElmSuite.Expected

type Answer =
    /// It was not made, for errors with these codes.
    | NotMade of codes: string list * output: string
    | Ended of exitCode: int * output: string
    | TooLong

/// Most programs of the suite are a page, which nothing runs. This runs one: it works the page out.
[<Literal>]
let private Starter = "ElmSuiteStarter"

let private starterOf name =
    $"""module {Starter} exposing (main)

import Html exposing (Html)
import Task exposing (Task)
import {name}


main : Task x ()
main =
    shown {name}.main


shown : Html msg -> Task x ()
shown page =
    let
        _ =
            Debug.toString page
    in
    Task.succeed ()
"""

/// The text of a module's `main`, with its signature.
let private mainOf source =
    Regex.Matches(source, @"^main\b.*(?:\n(?:[ \t].*)?)*", RegexOptions.Multiline)
    |> Seq.map _.Value
    |> String.concat "\n"

let private isProgram source = Regex.IsMatch(mainOf source, @"\b(Program|worker|Browser)\b")

/// The module and those that it imports from its own folder.
let private copy (folder: string) (into: string) (name: string) =
    let taken = HashSet<string>()
    let rec take (name: string) =
        let file = name.Replace('.', '/') + ".elm"
        let path = Path.Combine(folder, "src", file)
        if File.Exists path && taken.Add name then
            let target = Path.Combine(into, "src", file)
            Directory.CreateDirectory(Path.GetDirectoryName target) |> ignore
            File.Copy(path, target)
            for import in Regex.Matches(File.ReadAllText path, @"^import\s+([\w.]+)", RegexOptions.Multiline) do
                take import.Groups[1].Value
    take name
    File.Copy(Path.Combine(folder, "elm.json"), Path.Combine(into, "elm.json"))

let private codeIn = Regex(@"^\S+\.elm:\d+:\d+: ([A-Z]\d{3}): ", RegexOptions.Multiline)

let private answerOf exitCode (output: string) =
    if exitCode = 1 then
        NotMade([ for found in codeIn.Matches output -> found.Groups[1].Value ] |> List.distinct, output)
    else
        Ended(exitCode, output)

let private runIn (program: string) (limit: TimeSpan) variables arguments : Task<Answer> = task {
    let start = ProcessStartInfo(program, (arguments: string list))
    start.RedirectStandardInput <- true
    start.RedirectStandardOutput <- true
    start.RedirectStandardError <- true
    for name, value in variables do
        start.Environment[name] <- value
    use running = Process.Start start
    running.StandardInput.Close()
    let written = running.StandardOutput.ReadToEndAsync()
    let told = running.StandardError.ReadToEndAsync()
    use stop = new Threading.CancellationTokenSource(limit)
    try
        do! running.WaitForExitAsync stop.Token
        let! written = written
        let! told = told
        return answerOf running.ExitCode (written + told)
    with :? OperationCanceledException ->
        running.Kill true
        return TooLong
}

/// What becomes of this program. `folder` is the one of its group, with an elm.json.
let run (program: string) (limit: TimeSpan) (folder: string) (test: Test) : Task<Answer> = task {
    let into = Directory.CreateTempSubdirectory("dotelm-suite-").FullName
    try
        let name = test.Name.Substring(test.Name.IndexOf '/' + 1)
        copy folder into name
        let hasMain = mainOf test.Source <> ""
        let starts = if isProgram test.Source then name else Starter
        if hasMain && starts = Starter then
            File.WriteAllText(Path.Combine(into, "src", Starter + ".elm"), starterOf name)
        let arguments =
            if hasMain then
                [ "run"; "--project"; into; "--main"; starts + ".main" ]
            else
                [ "build"; "--project"; into; "--out"; Path.Combine(into, "made.dll") ]
        return! runIn program limit test.Variables arguments
    finally
        Directory.Delete(into, true)
}
