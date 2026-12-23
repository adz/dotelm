module DotElm.Tests.ToolsTests

open System
open System.IO
open System.Text
open DotElm.Cli
open DotElm.Programs
open Xunit

let private run script input = Tools.run "/bin/sh" [ "-c"; script ] (Path.GetTempPath()) input |> Host.run
let private text bytes = Result.map (fun (bytes: byte array) -> Encoding.UTF8.GetString bytes) bytes

[<Fact>]
let ``a program gets its input and folder, and its output comes back whole`` () =
    Assert.Equal(Ok "héllo", text (run "cat" "héllo"))
    Assert.Equal(Ok "", text (run "cat" ""))
    Assert.Equal(Ok(Path.GetTempPath().TrimEnd('/')), text (run "pwd" "") |> Result.map _.Trim())
    Assert.Equal<byte array>([| 0uy; 255uy; 10uy |], run "printf '\\000\\377\\n'" "" |> Result.defaultValue [||])

[<Fact>]
let ``much input, output and error text at once cannot block`` () =
    let long = String('x', 3_000_000)
    Assert.Equal(Ok long, text (run "head -c 1000000 /dev/zero >&2; cat" long))

[<Fact>]
let ``a program that fails or is missing says so`` () =
    Assert.Equal(Error(Tools.Problem.Refused "no such thing"), run "echo part; echo no such thing >&2; exit 3" "")
    // It may end without reading what it was given.
    Assert.Equal(Error(Tools.Problem.Refused "done"), run "echo done >&2; exit 1" (String('x', 3_000_000)))
    match Tools.run "/no/such/program" [] (Path.GetTempPath()) "" |> Host.run with
    | Error(Tools.Problem.NotStarted _) -> ()
    | other -> failwith $"%A{other}"

[<Fact>]
let ``a program that runs out of time is stopped with what it started, even if it never reads`` () =
    let within milliseconds script input =
        Tools.runWithin milliseconds "/bin/sh" [ "-c"; script ] input |> Option.map text
    Assert.Equal(Some(Ok "héllo"), within 20000 "cat" "héllo")
    Assert.Equal(Some(Error(Tools.Problem.Refused "no")), within 20000 "echo no >&2; exit 1" "")
    let path = Path.GetTempFileName()
    let watch = Diagnostics.Stopwatch.StartNew()
    Assert.Equal(None, within 1000 $"sleep 60 & echo $! > {path}; wait" (String('x', 3_000_000)))
    Assert.InRange(watch.ElapsedMilliseconds, 900L, 15000L)
    let identifier = Int32.Parse(File.ReadAllText path)
    File.Delete path
    let gone () =
        try
            use child = Diagnostics.Process.GetProcessById identifier in child.HasExited
        with :? ArgumentException ->
            true
    Assert.True(Threading.SpinWait.SpinUntil(gone, 2000))
