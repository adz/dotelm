/// Asks both provers about every rule of some projects, and writes a line for each rule.
module DotElm.TwoProvers.Program

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.TwoProvers.Projects
open Axial

/// Each program is kept with what Dafny said of it, such as `Round2.dfy`.
let private askKeeping (project: string) library (folder: string) (sources: SourceFile list) =
    let solver = Solver.findZ3 surroundings.Z3
    let watch = Stopwatch()
    let mutable round = 0
    let dafny (program: string) =
        round <- round + 1
        // The name is in what Dafny says.
        let path = Path.Combine(folder, "Rules.dfy")
        File.WriteAllText(path, program)
        watch.Start()
        let said = Dafny.said solver [] path
        watch.Stop()
        File.WriteAllText(path + ".said", said)
        File.Copy(path, Path.Combine(folder, $"Round{round}.dfy"), true)
        File.Copy(path + ".said", Path.Combine(folder, $"Round{round}.dfy.said"), true)
        said
    let answer = Asking.ask (writtenOut project library sources) dafny
    answer, watch.ElapsedMilliseconds

/// A rule of the prover here, such as `insert/ensures2` of a module, and what Dafny says of it.
let private byDafny (answer: Asking.Answer) (standing: Set<string>) (property: GlobalName) =
    let words = property.Name.Split('/', 2)
    let name = String.Join("_", property.Module.Name @ [ words[0].Replace("_", "__") ])
    let promise =
        if words.Length = 2 && Regex.IsMatch(words[1], @"^ensures\d+$") then name + "/" + words[1].Substring 7 else ""
    // What needs something else that can't be written says so, and the reason is there.
    let rec because name =
        let reason = answer.LeftOut[name]
        let needed = Regex.Match(reason, @"^it needs (.*)\.([^.]+)$")
        let next = needed.Groups[1].Value.Replace('.', '_') + "_" + needed.Groups[2].Value.Replace("_", "__")
        if needed.Success && answer.LeftOut.ContainsKey next then because next else reason
    if answer.LeftOut.ContainsKey name then
        "left out", because name
    elif answer.Without.Contains promise then
        "refused", "the promise"
    elif not (answer.Parts.ContainsKey name) then
        "not asked", ""
    elif answer.Refused.ContainsKey name then
        "refused", String.Join("; ", answer.Refused[name])
    elif standing.Contains name && answer.Refused.ContainsKey(name + Asking.lemma) then
        "refused", String.Join("; ", answer.Refused[name + Asking.lemma])
    elif standing.Contains name then
        "proved", ""
    else
        "refused", "it calls " + String.Join(" ", answer.Parts[name].Uses |> List.filter (standing.Contains >> not))

let private compare (out: string) (projects: string list) =
    Native.compilerWith "-O0" |> Host.run |> orFail |> ignore
    Directory.CreateDirectory out |> ignore
    for project in projects do
        let label = project.TrimEnd('/').Replace("/", "_")
        try
            let library = libraryOf project
            let sources = sourcesOf project
            let own = Stopwatch.StartNew()
            let report =
                Proving.prove (Proving.Known []) surroundings project library sources
                |> Host.run
                |> orFail
                |> Result.defaultWith (Diagnostics.text >> failwith)
            own.Stop()
            let folder = Path.Combine(out, label)
            Directory.CreateDirectory folder |> ignore
            let answer, milliseconds = askKeeping project library folder sources
            let standing = Asking.standing answer
            let lines = [
                for found in report.Answers do
                    let verdict, reason = byDafny answer standing found.Property
                    let home = String.Join(".", found.Property.Module.Name)
                    let why = found.Reason |> Option.defaultValue ""
                    String.Join(
                        "\t",
                        [
                            label
                            home + "." + found.Property.Name
                            found.Verdict.Word
                            verdict
                            reason
                            why.Replace("\n", " ")
                        ]
                    )
            ]
            File.WriteAllLines(Path.Combine(folder, "rules.tsv"), lines)
            let took = $"own {own.ElapsedMilliseconds} ms\tdafny {milliseconds} ms in {answer.Rounds}"
            printfn $"{label}\trules {lines.Length}\t{took}"
        with error ->
            printfn $"{label}\tFAILED {error.Message.Split('\n') |> Array.truncate 3 |> String.concat (string ' ')}"

[<EntryPoint>]
let main arguments =
    match List.ofArray arguments with
    | [ "measure"; "own"; project; edits ] -> Measure.own project edits
    | [ "measure"; "dafny"; project; edits ] -> Measure.dafny project edits
    | out :: projects when out <> "measure" -> compare out projects
    | _ -> failwith "Say where the answers go and which projects are asked about."
    0
