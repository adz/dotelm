/// Measures the trial prover on the rules and promises of one project.
module DotElm.Speed.Opened

open System
open System.Diagnostics
open DotElm.Cli
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

let private modulesOf catalog (sources: SourceFile list) =
    let snapshot, reply = Session.empty catalog |> Session.update 1L (List.map Session.Replace sources)
    if not reply.Diagnostics.IsEmpty then failwith (Diagnostics.text reply.Diagnostics)
    Session.modules snapshot |> Map.map (fun _ -> Lower.run (Bootstrap.meanings catalog) reply.Interfaces)

let private rulesIn (modules: Map<ModuleId, Module>) = [
    for owner in modules.Values do
        if owner.Path.Replace('\\', '/').Split '/' |> Array.contains "checks" then
            for item in Definitions.ofModule owner do
                let isRule = snd (Arrows.split item.Body.Type) = ChecksInput.boolType
                if isRule && owner.Exports.Contains item.Name.Name then item
]

let private describe =
    function
    | ChecksOpened.Proved(steps, isInductive) -> $"proved after {steps} steps, by induction: {isInductive}"
    | ChecksOpened.Undecided -> "not proved"
    | ChecksOpened.Outside reason -> "outside: " + reason

let run catalog folder =
    let sources =
        match Project.checks folder |> Host.run with
        | Ok sources -> sources
        | Error problem -> failwith (string problem)
    let modules = modulesOf catalog sources
    let types = modules.Values |> Seq.collect _.Types |> Seq.map (fun item -> item.Name, item) |> Map.ofSeq
    let z3 = ChecksZ3.findZ3 None
    let setting (name: string) other =
        match Environment.GetCommandLineArgs() |> Array.tryFind _.StartsWith(name + "=") with
        | Some text -> int (text.Substring(name.Length + 1))
        | None -> other
    let effort, steps = setting "effort" 2000000, setting "steps" 2
    let clock = Stopwatch.StartNew()
    let rules = rulesIn modules
    let roots = Seq.append (rules |> List.map _.Name) (modules.Values |> Seq.collect _.Conditions |> Seq.map _.Function)
    let library = ChecksOpened.library ChecksPrimitives.views Set.empty types modules roots
    let answers = ChecksOpened.prove z3 effort steps library modules rules
    let time = clock.Elapsed.TotalSeconds
    for item, answer in answers.Promises do
        printfn "  %s ensures%d: %s" item.Function.Name item.Number (describe answer)
    for rule, answer in answers.Rules do
        printfn "  %s: %s" rule.Name.Name (describe answer)
    let count = answers.Rules |> List.filter (fun (_, answer) -> answer.IsProved) |> List.length
    printfn "%d of %d rules proved in %.2f s" count answers.Rules.Length time
    0
