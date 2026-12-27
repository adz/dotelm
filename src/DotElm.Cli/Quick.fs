/// Everything about a project, from what the compiler in Elm says of it. It keeps what it found, so that after an edit
/// only the tests and rules that can come out differently are run and proved.
module DotElm.Cli.Quick

open System
open System.Collections.Generic
open System.IO
open System.Text.RegularExpressions
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Programs

/// Whether there are rules, only the compiler knows. With these it does not have to be asked.
let private hasRules (source: SourceFile) =
    source.Path.StartsWith("checks/", StringComparison.Ordinal)
    || Regex.IsMatch(source.Text, @"^\s*(requires|ensures|invariant)\b", RegexOptions.Multiline)

/// Recordings are played back by the compiler in F#.
let private hasRecordings project =
    FileSystem.directoryExists (Path.Combine(project, "tests", "recordings")) |> Host.run <> Ok false

type Checker
    (
        project: string,
        library: Native.Own,
        assemblies: Reflection.Assembly list,
        surroundings: Surroundings,
        memory: Remembered.Place option
    ) =
    // The compiler in F# has another memory, because it gives tests other numbers.
    let place = memory |> Option.map (fun place -> { place with Path = place.Path + "-quick" })
    let before = place |> Option.map (Remembered.load >> Host.get) |> Option.defaultValue Remembered.nothing
    let passed = TestSuite.Passed(before.Passed |> Seq.map KeyValuePair)
    let mutable proofs = before.Proofs
    let mutable kept = before.Passed

    /// The one of the last time, unless the program uses other types from .NET now.
    let mutable checker: (Map<GlobalName, GlobalName> * Checks.Checker) option = None
    let checkerOf contents =
        match checker with
        | Some(before, found) when before = contents -> found
        | _ ->
            let made = Checks.Checker(Generate.Library.load assemblies, contents, surroundings)
            made.Remember proofs
            checker <- Some(contents, made)
            made

    let tests unlessRules =
        Timing.step "the tests" (fun () -> TestSuite.alone library assemblies project unlessRules passed surroundings)

    /// The tests run while the rules are proved.
    let whole hasTests sources =
        flow {
            let! tests = Flow.sync (fun () -> if hasTests then tests false else None) |> Flow.fork
            match Told.core project library sources with
            | None -> return None
            | Some(Told.Errors errors) -> return Some(Everything.withMistakes errors, None)
            | Some(Told.Program program) ->
                let checker = checkerOf program.Contents
                let rules = Everything.proveCore checker program
                proofs <- checker.Kept |> Seq.map (fun entry -> entry.Key, entry.Value) |> List.ofSeq
                let! tests = Fiber.join tests
                return
                    if hasTests && tests.IsNone then
                        None
                    else
                        Some(Everything.together rules (tests |> Option.map fst), tests)
        }
        |> Flow.scoped
        |> Host.get

    let remember () =
        let found: Remembered.Memory = { Proofs = proofs; Passed = kept; Searched = Set.empty }
        place |> Option.iter (fun place -> Remembered.save place found |> Host.get)

    /// What was proved so far.
    member internal _.Proofs = proofs

    /// Nothing for a project that needs the compiler in F#, or when the one in Elm cannot be asked.
    member _.Check(sources: SourceFile list) : (string list * Everything.Answer) option =
        if hasRecordings project then
            None
        else
            let hasTests = List.exists TestAdapter.isSuite sources
            let quick = if hasTests && not (List.exists hasRules sources) then tests true else None
            let answer =
                match quick with
                | Some(report, used) -> Some(Everything.withTests report, Some(report, used))
                | None -> whole hasTests sources
            answer
            |> Option.map (fun (answer, tests) ->
                tests |> Option.iter (fun (_, used) -> kept <- used)
                Timing.step "keeping what was found" remember
                Bootstrap.noticesUnder library.RepeatedImports sources, answer)
