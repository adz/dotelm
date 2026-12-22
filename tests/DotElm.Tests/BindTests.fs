/// `dotelm bind`: Elm modules and their C#, written from a list of .NET methods.
module DotElm.Tests.BindTests

open System
open System.IO
open System.Threading
open DotElm
open DotElm.Core
open DotElm.Cli
open DotElm.Cli.Bind
open DotElm.Compiler
open DotElm.Compiler.Checking
open Xunit

let private library = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../../examples/files/library"))
let private list = Path.Combine(library, "files.bind.json")
let private request () =
    match Bind.read (File.ReadAllText list) with
    | Ok request -> request
    | Error problem -> failwith problem
let private elmOf request = Bind.elmModule "files.bind.json" request (Bind.bind request)
let private only (functions: (string * string) list) = {
    request () with
        Functions =
            functions
            |> List.map (fun (elm, method) -> {
                Elm = elm
                Method = method
                Pure = false
                Total = false
                NeverNull = false
            })
}

[<Fact>]
let ``the example's files are what its list makes`` () =
    let request = request ()
    let bound = Bind.bind request
    let elm, code = Bind.files library request
    Assert.Equal(Bind.elmModule "files.bind.json" request bound, File.ReadAllText elm)
    Assert.Equal(Bind.csharpFile "files.bind.json" request bound, File.ReadAllText code)

[<Fact>]
let ``Elm types follow what .NET says of its nulls`` () =
    let elm = elmOf (request ())
    for line in
        [
            "combine : String -> String -> Result Failure String"
            "extension : Maybe String -> Result Failure (Maybe String)"
            "toInt : String -> Result Failure Int"
            "larger : Int -> Int -> Int"
            "readText : String -> Task Failure String"
            "writeText : String -> Maybe String -> Task Failure ()"
            "exists : Maybe String -> Task Failure Bool"
            "files : String -> Task Failure (List String)"
            "join : Maybe String -> List (Maybe String) -> Result Failure String"
            "variable : String -> Task Failure (Maybe String)"
            "reader : String -> Task Failure Reader"
            "readLine : Reader -> Task Failure (Maybe String)"
        ] do
        Assert.Contains("\n" + line + "\n", elm)

[<Fact>]
let ``what cannot be bound is left out, with the reason`` () =
    let refused =
        only [
            "parse", "System.Int32.TryParse(System.String, System.Int32&)"
            "max", "System.Math.Max"
            "watcher", "System.IO.FileSystemWatcher..ctor(System.String)"
            "missing", "System.IO.Nowhere.Thing"
        ]
        |> Bind.bind
        |> _.Refused
        |> List.map (fun (wanted, why) -> wanted.Elm, why)
    Assert.Equal<(string * string) list>(
        [
            "parse", "result is passed by reference"
            "max", (snd refused[1])
            "watcher", "it makes a System.IO.FileSystemWatcher, which has no Elm type: name it under \"types\""
            "missing", "there is no type System.IO.Nowhere"
        ],
        refused
    )
    Assert.StartsWith("Max has overloads, so give its parameter types: ", snd refused[1])

[<Fact>]
let ``a pure method may not be async or stoppable or give nothing`` () =
    let listedPure (elm, method) = { Elm = elm; Method = method; Pure = true; Total = false; NeverNull = false }
    let refused =
        {
            request () with
                Functions = [
                    listedPure (
                        "read",
                        "System.IO.File.ReadAllTextAsync(System.String, System.Threading.CancellationToken)"
                    )
                    listedPure ("delete", "System.IO.File.Delete")
                ]
        }
        |> Bind.bind
        |> _.Refused
        |> List.map (fun (wanted, why) -> wanted.Elm, why)
    Assert.Equal<(string * string) list>(
        [
            "read", "it is async, so it cannot be pure"
            "delete", "it is listed as pure but gives nothing, so it would do nothing"
        ],
        refused
    )

let private helpers =
    """module Main exposing (main)

import Files
import Task exposing (Task)


expect : String -> a -> a -> Task String ()
expect what wanted found =
    if wanted == found then
        Task.succeed ()

    else
        Task.fail (what ++ ": " ++ Debug.toString found)


named : Result Files.Failure a -> Result String a
named =
    Result.mapError Files.failureName


missing : String -> Task x String
missing path =
    Files.readText path |> Task.map (\_ -> "") |> Task.onError (Files.failureName >> Task.succeed)


failed : Task Files.Failure a -> Task String a
failed =
    Task.mapError (\failure -> Files.failureName failure ++ " " ++ Files.failureMessage failure)


"""

let private program folder =
    helpers
    + $"""main : Task String ()
main =
    case Files.combine "{folder}" "note.txt" of
        Err failure ->
            Task.fail (Files.failureName failure)

        Ok path ->
            Files.writeText path (Just "first\nsecond")
                |> failed
                |> Task.andThen (\_ -> Files.readText path |> failed)
                |> Task.andThen (expect "read" "first\nsecond")
                |> Task.andThen (\_ -> Files.exists (Just path) |> failed)
                |> Task.andThen (expect "exists" True)
                |> Task.andThen (\_ -> Files.files "{folder}" |> failed)
                |> Task.andThen (expect "files" [ path ])
                |> Task.andThen
                    (\_ -> expect "join" (Ok "a, b") (named (Files.join (Just ", ") [ Just "a", Just "b" ])))
                |> Task.andThen (\_ -> missing (path ++ ".missing"))
                |> Task.andThen (expect "missing" "System.IO.FileNotFoundException")
                |> Task.andThen (\_ -> Files.variable "DOTELM_BIND_TEST_NEVER_SET" |> failed)
                |> Task.andThen (expect "variable" Nothing)
                |> Task.andThen (\_ -> Files.reader "a\nb" |> failed)
                |> Task.andThen (\reader -> Task.sequence (List.repeat 3 (Files.readLine reader |> failed)))
                |> Task.andThen (expect "lines" [ Just "a", Just "b", Nothing ])
                |> Task.andThen (\_ -> expect "extension" (Ok (Just ".txt")) (named (Files.extension (Just path))))
                |> Task.andThen (\_ -> expect "larger" 9 (Files.larger 3 9))
                |> Task.andThen (\_ -> expect "number" (Ok 42) (named (Files.toInt "42")))
                |> Task.andThen (\_ -> expect "not a number" (Err "System.FormatException") (named (Files.toInt "x")))
                |> Task.andThen
                    (\_ -> expect "too large" (Err "System.OverflowException") (named (Files.toInt "99999999999")))
"""

[<Fact>]
let ``an Elm program uses what was bound, and every exception is a failure it can read`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-bind-"
    try
        let catalog =
            Bootstrap.load Libraries.root
            |> Result.bind (Bootstrap.add library)
            |> Result.defaultWith (Diagnostics.text >> failwith)
        let image =
            Build.program
                "Bound"
                catalog
                [ typeof<Order>.Assembly; typeof<Example.Files.FilesBindings>.Assembly ]
                [
                    {
                        Id = { Package = "app"; Name = [ "Main" ] }
                        Path = "src/Main.elm"
                        Text = program folder.FullName
                    }
                ]
                (Build.Purpose.Run "Main.main")
            |> Result.defaultWith failwith
        use stop = new CancellationTokenSource(TimeSpan.FromSeconds 30.)
        // A failed expectation is written to the error output, and gives 1.
        Assert.Equal(
            0,
            Host.Run(Host.Load(new MemoryStream(image)), Services.None, stop.Token).GetAwaiter().GetResult()
        )
    finally
        folder.Delete true
