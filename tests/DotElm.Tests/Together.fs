/// The small programs of a group of tests as modules of a few projects, each proved once. Each test asks for the
/// answers about its own. Most of the time for a small program goes to starting a compiler and reading the libraries.
module DotElm.Tests.Together

open System
open System.Reflection
open System.Text.RegularExpressions
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Tests.Libraries
open Xunit
open Xunit.Sdk

type private Numbered = { Text: string; Module: string; Name: string }

/// How many programs a project has. For each rule that it proves by cases, the prover goes through all definitions of
/// the project, so with many more the time for that is longer than what a project less saves.
let private inOne = 10

let private header = Regex @"^module (\w+)"

/// The program as a module that no other test has.
let private numbered index text =
    let name = header.Match(text).Groups[1].Value
    { Text = text; Module = name; Name = $"{name}{index + 1}" }

let private sourceOf program = source program.Name (header.Replace(program.Text, $"module {program.Name}", 1))

/// The answer as the program would get it alone.
let private restored program (answer: Checks.Answer) : Checks.Answer =
    let plain (text: string) = Regex.Replace(text, $@"\b{program.Name}\b", program.Module)
    let found = answer.Diagnostic
    {
        answer with
            Property = { answer.Property with Module = { answer.Property.Module with Name = [ program.Module ] } }
            Counterexample = Option.map plain answer.Counterexample
            Reason = Option.map plain answer.Reason
            Diagnostic = {
                found with
                    Id = plain found.Id
                    Path = plain found.Path
                    Expected = plain found.Expected
                    Found = plain found.Found
                    Hint = plain found.Hint
            }
    }

/// The programs that the tests in this module prove, each one module that imports no other of them. `tests` is any type
/// that F# puts into that module.
type Programs(tests: Type) =
    let found = ResizeArray<string>()

    let casesOf (test: MethodInfo) =
        match test.GetCustomAttribute<FactAttribute>() with
        | null -> Seq.empty
        // F# gives one that does not use an argument a type for it, which only the framework fills in.
        | _ when test.ContainsGenericParameters -> Seq.empty
        | :? TheoryAttribute -> test.GetCustomAttributes<DataAttribute>() |> Seq.collect _.GetData(test)
        | _ -> Seq.singleton [||]

    let programs () =
        Proofs.onlyAsks.Value <- true
        try
            for test in tests.DeclaringType.GetMethods() do
                for case in casesOf test do
                    try
                        test.Invoke(null, BindingFlags.DoNotWrapExceptions, null, case, null) |> ignore
                    with Proofs.OnlyAsked ->
                        ()
        finally
            Proofs.onlyAsks.Value <- false
        found |> Seq.distinct |> Seq.mapi numbered |> List.ofSeq

    /// Those with a mistake in them are left out, and get their errors when they are proved alone.
    let rec prove programs =
        match Proofs.tryRun (List.map sourceOf programs) with
        | Ok(report: Checks.Report) ->
            let answers =
                report.Answers |> List.groupBy (fun answer -> List.last answer.Property.Module.Name) |> Map.ofList
            Map.ofList [
                for program in programs ->
                    let own = answers |> Map.tryFind program.Name |> Option.defaultValue []
                    program.Text, { report with Answers = List.map (restored program) own }
            ]
        | Error errors ->
            let wrong = errors |> List.map (fun (error: Diagnostic) -> error.Path) |> Set.ofList
            let right = programs |> List.filter (fun program -> not (wrong.Contains (sourceOf program).Path))
            if right.Length = programs.Length then failwith (Diagnostics.text errors) else prove right

    let reports =
        lazy
            (Map.ofList [
                for project in List.chunkBySize inOne (programs ()) do
                    let proved = lazy (prove project)
                    for program in project do
                        program.Text, proved
            ])

    /// What the prover says of this program.
    member _.Run(text: string) : Checks.Report =
        if Proofs.onlyAsks.Value then
            found.Add text
            raise Proofs.OnlyAsked
        match reports.Value |> Map.tryFind text |> Option.bind (_.Value >> Map.tryFind text) with
        | Some report -> report
        | None -> Proofs.run [ moduleOf text ]
