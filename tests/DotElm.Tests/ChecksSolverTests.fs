[<Xunit.Collection("serial")>]
module DotElm.Tests.ChecksSolverTests

open System
open System.Diagnostics
open System.IO
open DotElm
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Tests.GenerateTests
open Xunit

[<Fact>]
let ``both solvers are measured on thirty two realistic rules and replay their answers`` () =
    let text = File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "fixtures/realistic/Properties.elm"))
    let modules = lower [ { source "Realistic" text with Path = "checks/Realistic.elm" } ]
    let owner = modules[appModule "Realistic"]
    let roots = owner.Definitions |> List.collect snd |> List.filter (fun d -> d.Name.Name.StartsWith "law")
    Assert.Equal(32, roots.Length)
    let definitions =
        modules
        |> Map.values
        |> Seq.collect (fun m -> m.Definitions |> List.collect snd)
        |> Seq.map (fun d -> d.Name, d)
        |> Map.ofSeq
    let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun t -> t.Name, t) |> Map.ofSeq
    let rec arguments =
        function
        | Type.Function(a, b) -> a :: arguments b
        | _ -> []
    let plans =
        roots |> List.map (fun d -> ChecksInput.make types (arguments d.Body.Type) |> Result.defaultWith failwith)
    let bridge = appModule "SolverReplay"
    let wrappers = List.zip roots plans |> List.mapi (fun i (root, plan) -> Checks.wrapper bridge i owner root plan)
    let adapter: Module = {
        Id = bridge
        Path = "checks/SolverReplay"
        SourceText = ""
        Annotations = Map.empty
        Conditions = []
        Invariants = []
        Document = "checks/SolverReplay"
        SourceHash = [||]
        Sites = roots |> List.map (fun d -> owner.Sites[d.Body.Site]) |> List.toArray
        Types = []
        Definitions = [ false, wrappers ]
        Exports = wrappers |> List.map (fun d -> d.Name.Name) |> Set.ofList
        Externals = modules |> Map.values |> Seq.collect (fun m -> m.Externals |> Map.toSeq) |> Map.ofSeq
    }
    let running =
        Generated.Running(
            Generated.image
                (Bootstrap.contents catalog.Value)
                (modules.Add(bridge, adapter))
                (wrappers |> List.map _.Name)
            |> verified
        )
    try
        running.Start()
        for solver in [ "diagram"; "z3" ] do
            let timer = Stopwatch.StartNew()
            let mutable answered, proved, refuted = 0, 0, 0
            for index in 0 .. roots.Length - 1 do
                let root, plan = roots[index], plans[index]
                let run =
                    running.Assembly
                        .GetType("SolverReplay")
                        .GetMethod($"check{index}")
                        .CreateDelegate<Func<ElmList<int64>, bool>>()
                let compiled values =
                    let input = Array.foldBack (fun n rest -> ElmList<int64>(n, rest)) values ElmList<int64>.Empty
                    try
                        run.Invoke input
                    with :? ElmFault ->
                        false
                let outcome =
                    if solver = "diagram" then
                        ChecksSymbolic.solve (ChecksTranslate.context definitions) 30000 root plan (fun () -> false)
                    else
                        ChecksZ3.solve
                            (ChecksTranslate.context definitions)
                            { Path = ChecksZ3.findZ3 ((TestSurroundings.current ()).Z3); Timeout = 2000 }
                            root
                            plan
                match outcome with
                | ChecksOutcome.Valid ->
                    answered <- answered + 1
                    proved <- proved + 1
                    for n in [ Int64.MinValue; Int64.MaxValue; -1L; 0L; 1L; 999L; 1000L; 1001L ] do
                        let values = plan.Bits |> Array.map (fun bit -> if bit then (if n = 0L then 0L else 1L) else n)
                        Assert.True(compiled values, $"unsound {solver} proof: {root.Name.Name} at {n}")
                | ChecksOutcome.Counterexample values ->
                    answered <- answered + 1
                    refuted <- refuted + 1
                    Assert.False(compiled values, $"bad {solver} counterexample: {root.Name.Name}")
                | ChecksOutcome.Incomplete _ -> ()
            printfn
                "M9b realistic %s: %d/32 answered (%d proved, %d refuted), %d ms"
                solver
                answered
                proved
                refuted
                timer.ElapsedMilliseconds
            Assert.True(answered >= 10, $"{solver} answered only {answered} realistic rules")
    finally
        running.Context.Unload()

[<Fact>]
let ``z3 stops after a fixed amount of work, so a busy machine does not change its answers`` () =
    let settings = ChecksZ3.settings { Path = "z3"; Timeout = 150 }
    // Time is only a safety net, well beyond what that work takes.
    Assert.Equal<string list>([ "(set-option :rlimit 600000)"; "(set-option :timeout 900)" ], settings)
    let script =
        String.concat
            "\n"
            (settings
             @ [
                 "(declare-const a (_ BitVec 64))"
                 "(assert (= (bvmul a a) (_ bv1234567890123 64)))"
                 "(check-sat)"
                 "(get-info :reason-unknown)"
             ])
    let ask () =
        match
            DotElm.Programs.Tools.runWithin 10000 (ChecksZ3.findZ3 ((TestSurroundings.current ()).Z3)) [ "-in" ] script
        with
        | Some(Ok(reply: byte array)) -> Text.Encoding.UTF8.GetString reply
        | other -> failwith $"z3 did not answer: {other}"
    let first = ask ()
    Assert.Equal(first, ask ())
