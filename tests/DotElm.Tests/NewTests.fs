/// `dotelm new` and `dotelm run`, as someone uses them in a folder of their own.
module DotElm.Tests.NewTests

open System
open System.Diagnostics
open System.IO
open System.Threading
open Xunit

let private start folder (arguments: string list) =
    let host = Environment.ProcessPath
    let start = ProcessStartInfo(host, RedirectStandardOutput = true, RedirectStandardError = true)
    start.WorkingDirectory <- folder
    start.ArgumentList.Add(Path.Combine(AppContext.BaseDirectory, "dotelm.dll"))
    arguments |> List.iter start.ArgumentList.Add
    Process.Start start

let private dotelm folder arguments =
    use running = start folder arguments
    let output, errors = running.StandardOutput.ReadToEndAsync(), running.StandardError.ReadToEndAsync()
    if not (running.WaitForExit 120_000) then
        running.Kill true
        failwith $"{arguments} did not end."
    running.ExitCode, output.Result, errors.Result

let private inFolder (work: string -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-new-"
    try
        work folder.FullName
    finally
        folder.Delete true

let private expect code (part: string) (result: int * string * string) =
    let found, output, errors = result
    Assert.True((found = code), $"{found}: {output}{errors}")
    Assert.Contains(part, output + errors)

[<Fact>]
let ``a new program runs, checks, and may be released`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 "dotelm run --project ."
        let shop = Path.Combine(folder, "shop")
        dotelm shop [ "run"; "--project"; "."; "--"; "4200" ] |> expect 0 "With delivery: 4700 cents"
        dotelm shop [ "check"; "--project"; "." ] |> expect 0 "OK: 3 rules proved, 2 tests passed."
        dotelm shop [ "format"; "--project"; "."; "--check" ] |> expect 0 ""
        dotelm shop [ "build"; "--project"; "."; "--main"; "Main.main"; "--release"; "--out"; "out/Shop.dll" ]
        |> expect 0 "3 proved, 0 tested not proved"
        dotelm folder [ "new"; "shop" ] |> expect 2 "already there")

[<Fact>]
let ``a new control program builds its .NET code, and Ctrl+C makes the outputs safe`` () =
    if not (OperatingSystem.IsWindows()) then
        inFolder (fun folder ->
            dotelm folder [ "new"; "tank"; "--control" ] |> expect 0 "Made tank"
            let tank = Path.Combine(folder, "tank")
            use running = start tank [ "run"; "--project"; "." ]
            let errors = running.StandardError.ReadToEndAsync()
            let first = running.StandardOutput.ReadLineAsync()
            if not (first.Wait 120_000) then
                running.Kill true
                failwith "The tank did not start."
            Assert.True((first.Result = "level 0, temperature 20: inlet on"), $"{first.Result}{errors}")
            use interrupt = Process.Start("kill", [ "-INT"; string running.Id ])
            interrupt.WaitForExit()
            let rest = running.StandardOutput.ReadToEndAsync()
            Assert.True(running.WaitForExit 30_000)
            Assert.EndsWith("inlet off\n", rest.Result)
            Assert.Equal(130, running.ExitCode)
            dotelm tank [ "check"; "--project"; "." ] |> expect 0 "OK: 5 rules proved, 2 tests passed."
            dotelm tank [ "format"; "--project"; "."; "--check" ] |> expect 0 "")

[<Fact>]
let ``a library is built again when its code changes, and its mistakes are told`` () =
    inFolder (fun folder ->
        dotelm folder [ "new"; "tank"; "--control" ] |> expect 0 ""
        let tank = Path.Combine(folder, "tank")
        let effects () = dotelm tank [ "effects"; "--project"; "." ]
        effects () |> expect 0 "IPlant"
        let plant = Path.Combine(tank, "plant", "Plant.fs")
        let right = File.ReadAllText plant
        Thread.Sleep 20
        File.WriteAllText(plant, right.Replace("abstract Level:", "abstract Levle:"))
        effects () |> expect 2 "Plant.fs("
        File.WriteAllText(plant, right)
        effects () |> expect 0 "IPlant")

[<Theory>]
[<InlineData("{ \"libraries\": [ \"gone\" ] }", "there is no folder")>]
[<InlineData("{ \"library\": [] }", "\"library\" means nothing here")>]
[<InlineData("{ \"libraries\": \"plant\" }", "it must be like")>]
[<InlineData("[]", "it must be like")>]
[<InlineData("{", "dotelm.json: ")>]
let ``a dotelm.json that is not right is told`` (text: string, expected: string) =
    inFolder (fun folder ->
        dotelm folder [ "new"; "shop" ] |> expect 0 ""
        File.WriteAllText(Path.Combine(folder, "shop", "dotelm.json"), text)
        dotelm folder [ "check"; "--project"; "shop" ] |> expect 2 expected)
