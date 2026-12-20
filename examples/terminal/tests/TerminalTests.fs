module Example.Terminal.Tests

open System
open System.IO
open System.Threading
open Example.Terminal
open Termacy.Elm
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Xunit

let private root =
    let rec up path =
        if File.Exists(Path.Combine(path, "Termacy.Elm.slnx")) then
            path
        else
            up (Path.GetDirectoryName path)

    up AppContext.BaseDirectory

let private folder = Path.Combine(root, "examples", "terminal")

let private image =
    lazy
        (let catalog =
            Bootstrap.load root
            |> Result.bind (Bootstrap.add (Path.Combine(folder, "library")))
            |> function
                | Ok value -> value
                | Error errors -> failwith (Diagnostics.text errors)

         let source =
             { Id = { Package = "app"; Name = [ "Main" ] }
               Path = "src/Main.elm"
               Text = File.ReadAllText(Path.Combine(folder, "app", "src", "Main.elm")) }

         match
             Build.program
                 "TerminalProof"
                 catalog
                 [ typeof<Terminal>.Assembly; typeof<Termacy.Elm.Core.Order>.Assembly ]
                 [ source ]
                 (Build.Purpose.Run "Main.main")
         with
         | Ok bytes -> Host.Load(new MemoryStream(bytes))
         | Error errors -> failwith errors)

let private run (terminal: ITerminal) =
    use stop = new CancellationTokenSource(TimeSpan.FromSeconds 20.)
    Host.Run(image.Value, Services.None.With<ITerminal>(terminal), stop.Token).GetAwaiter().GetResult()

let private json =
    """{"version":1,"diagnostics":[{"path":"src/é😀.elm","code":"T001","expected":"Int","found":"String","hint":"Use an Int.","range":{"start":{"line":3,"column":9}}}]}"""

let private rendered =
    "src/é😀.elm:3:9: T001: expected Int; found String. Use an Int.\n"

[<Fact>]
let ``streaming diagnostics preserve unicode and the last unterminated line`` () =
    let terminal = SimulatedTerminal([||], json + "\r\n" + json)
    Assert.Equal(0, run terminal)
    Assert.Equal(rendered + rendered, terminal.Output)
    Assert.Equal("", terminal.Errors)
    Assert.Equal(3, terminal.LineReads)
    Assert.Equal(0, terminal.WholeReads)

[<Fact>]
let ``whole input and argument errors are explicit`` () =
    let terminal = SimulatedTerminal([| "--whole" |], json)
    Assert.Equal(0, run terminal)
    Assert.Equal(rendered, terminal.Output)
    Assert.Equal(1, terminal.WholeReads)
    Assert.Equal(0, terminal.LineReads)
    let wrong = SimulatedTerminal([| "--wat" |], json)
    Assert.Equal(2, run wrong)
    Assert.Equal("usage: elm-diagnostics [--whole]\n", wrong.Errors)
    Assert.Equal(0, wrong.LineReads)

[<Fact>]
let ``bad JSON gives a failing exit but does not lose later lines`` () =
    let terminal = SimulatedTerminal([||], "not json\n" + json)
    Assert.Equal(1, run terminal)
    Assert.Equal(rendered, terminal.Output)
    Assert.Contains("invalid diagnostics JSON", terminal.Errors)

[<Fact>]
let ``closed output stops without draining an unbounded input`` () =
    let mutable reads = 0

    let terminal =
        { new ITerminal with
            member _.Arguments = [||]

            member _.ReadLine _ =
                reads <- reads + 1

                if reads > 1 then
                    failwith "read past closed pipe"

                Threading.Tasks.ValueTask<string>(json)

            member _.ReadAll _ = failwith "buffered input"
            member _.Write(_, _, _) = raise (ClosedOutput()) }

    Assert.Equal(0, run terminal)
    Assert.Equal(1, reads)

[<Fact>]
let ``ordinary IO failures do not masquerade as closed pipes`` () =
    let terminal =
        { new ITerminal with
            member _.Arguments = [||]
            member _.ReadLine _ = raise (IOException("input broke"))
            member _.ReadAll _ = failwith "buffered input"
            member _.Write(_, _, _) = Threading.Tasks.ValueTask.CompletedTask }

    Assert.Equal(1, run terminal)

[<Fact>]
let ``missing terminal is rejected before reading`` () =
    Assert.Throws<MissingServices>(fun () -> Host.Run(image.Value, Services.None).GetAwaiter().GetResult() |> ignore)
    |> ignore
