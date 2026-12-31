/// `build` and `run` make their programs with the compiler that is written in Elm.
module DotElm.Tests.AssembledTests

open System
open System.IO
open DotElm.Cli
open DotElm.Cli.Host
open DotElm.Cli.Sources
open DotElm.Core
open DotElm.Tests.Libraries
open Xunit

let private quickly folder library purpose =
    quickCompiler.Force() |> ignore
    let sources = Project.sources folder |> Host.run |> Result.defaultWith (string >> failwith)
    sources, Assembled.build id "Program" folder library sources purpose

let private purposeOf main = if main = "" then Assembled.Call else Assembled.Run main

[<Theory>]
[<InlineData("examples/modbus", "")>]
[<InlineData("examples/rules", "")>]
[<InlineData("src/DotElm.InElm", "")>]
[<InlineData("tests/DotElm.Tests/fixtures/types", "")>]
[<InlineData("tests/DotElm.Tests/fixtures/native", "Main.main")>]
[<InlineData("tests/DotElm.Tests/fixtures/native", "Talk.main")>]
let ``a program is made and verifies`` (folder: string) (main: string) =
    let _, made = quickly (Path.Combine(root, folder)) Libraries.own (purposeOf main)
    let image = made |> Result.defaultWith (Diagnostics.text >> failwith)
    Assert.Empty(Generated.verify image)

/// For each row the compiler once looked at all others again: 2,000 took 1.6 GB, and this many more than there is.
[<Theory>]
[<InlineData("rows a = ( a, [ {0} ] )", "{ level = @, isHigh = Just True }")>]
[<InlineData("rows a = put a { count = a, all = [] }\n\nput a model = { model | all = [ {0} ] }", "{ level = a + @ }")>]
let ``a list of thousands of rows is no problem`` (text: string) (row: string) =
    let rows = [ for number in 1..8000 -> row.Replace("@", string number) ] |> String.concat ", "
    let folder = Directory.CreateTempSubdirectory "dotelm-assembled"
    try
        let path = Path.Combine(folder.FullName, "src", "Rows.elm")
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, "module Rows exposing (rows)\n\n" + text.Replace("{0}", rows) + "\n")
        let _, made = quickly folder.FullName Libraries.own Assembled.Call
        Assert.Equal(
            "",
            match made with
            | Ok _ -> ""
            | Error problems -> Diagnostics.text problems
        )
    finally
        folder.Delete true

let private emittedWideRecord count decoder =
    let labels = [ for number in 1..count -> $"field{number}" ]
    let fields = labels |> List.map (fun name -> name + " = " + (if decoder then name else "1"))
    let row = "{ " + String.concat "\n        , " fields + "\n        }"
    let text =
        if decoder then
            let arguments = String.concat " " labels
            let reads = labels |> List.map (fun label -> $"        |> andField \"{label}\"")
            let chain = String.concat "\n" reads
            "module Wide exposing (value)\nimport Json.Decode as Decode\n\n"
            + $"value =\n    Decode.succeed (\\{arguments} ->\n        {row}\n    )\n{chain}\n\n"
            + "andField name = Decode.map2 (|>) (Decode.field name Decode.int)\n"
        else
            $"module Wide exposing (value)\n\nvalue =\n    {row}\n"
    let folder = Directory.CreateTempSubdirectory "dotelm-wide"
    try
        let path = Path.Combine(folder.FullName, "src", "Wide.elm")
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, text)
        let noQuestions _ _ = failwith "Emitting an assembly needs no answers."
        Native.talk folder.FullName Libraries.own Project.Part.Program [] "dotnet" noQuestions
        |> Host.run
        |> Result.defaultWith failwith
    finally
        folder.Delete true

let private checkWideRecordSize count decoder =
    let text = emittedWideRecord count decoder
    let loads = text.Split('\n') |> Array.filter (_.StartsWith("ldfld Record_", StringComparison.Ordinal))
    Assert.InRange(loads.Length, count, 8 * count)

[<Fact>]
let WideRecord600Test () =
    checkWideRecordSize 75 false
    checkWideRecordSize 600 false

[<Fact>]
let WideRecordDecoder300Test () =
    checkWideRecordSize 75 true
    checkWideRecordSize 300 true

[<Fact>]
let WideRecordUpdateTest () =
    let fields = [ for number in 1..40 -> $"field{number} = {number}" ] |> String.concat "\n        , "
    Generated.shows
        "(1,9,40)"
        ($"row =\n    {{ {fields}\n    }}\n"
         + """
change : { row | field1 : Int } -> { row | field1 : Int }
change before =
    { before | field1 = 9 }

it =
    let
        after = change row
    in
    ( row.field1, after.field1, after.field40 )
""")

/// A `main` that takes every kind of setting.
let private settings =
    """main : { size : Int, name : String, rate : Float, isOn : Bool, most : Maybe Int } -> Task.Task x ()
main { size, name, rate, isOn, most } =
    [ String.fromInt (size + Maybe.withDefault 1 most), name, String.fromFloat (rate / 2) ]
        |> (::) (if isOn then "on" else "off")
        |> String.concat
        |> Things.note
"""

/// A project with one module and a library, whose .NET code is in this assembly.
type private Mine() =
    let folder = Directory.CreateTempSubdirectory "dotelm-assembled"
    let write part (text: string) =
        let path = Path.Combine(folder.FullName, part)
        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
        File.WriteAllText(path, text)
    do
        for KeyValue(path, text) in BoundaryTests.library do
            write $"things/{path}" text
    member val Library: Native.Own =
        {
            Libraries.own with
                Folders = [ Path.Combine(folder.FullName, "things") ]
                Code = [ typeof<Things.Meter>.Assembly ]
        }
    member _.Write(part, text) = write part text
    member _.MadeWith library text =
        write "src/Main.elm" $"module Main exposing (main)\n\nimport Task\nimport Things\nimport Wrong\n\n{text}\n"
        quickly folder.FullName library (Assembled.Run "Main.main")
    member this.Made text = this.MadeWith this.Library text
    interface IDisposable with
        member _.Dispose() = folder.Delete true

[<Fact>]
let ``a project with its own library is made`` () =
    use mine = new Mine()
    for text in [ "main = Things.note \"x\""; settings ] do
        let _, made = mine.Made text
        let image = made |> Result.defaultWith (Diagnostics.text >> failwith)
        Assert.Empty(Generated.verify image)

[<Fact>]
let ``a module of a library that nothing exposed leads to is not read`` () =
    use mine = new Mine()
    mine.Write("things/src/Old.elm", "module Old exposing (..)\n\nimport Nowhere\n\n\nold =\n    1 +\n")
    Assert.True(Result.isOk (mine.Made "main = Things.note \"x\"" |> snd))

/// A project can say that the last import of a type counts.
[<Fact>]
let ``a type named in two imports is refused, or the last one counts`` () =
    use mine = new Mine()
    for name, content in [ "One", "One"; "Two", "Two" ] do
        mine.Write(
            $"src/{name}.elm",
            $"module {name} exposing (Id)\n\n\ntype alias Id =\n    {{ {content.ToLower()} : Int }}\n"
        )
    let text = "main = Task.succeed (idOf { two = 1 })\n\nidOf : Id -> Int\nidOf id = id.two"
    let imports = "import One exposing (Id)\nimport Two exposing (Id)\n"
    Assert.True(Result.isError (mine.Made(imports + text) |> snd))
    let library = { mine.Library with RepeatedImports = Settings.RepeatedImports.LastCounts }
    Assert.True(Result.isOk (mine.MadeWith library (imports + text) |> snd))

/// Which of them are made. Each has a value `main` that runs, but for what is said to be wrong.
[<Theory>]
[<InlineData("(main)", "main = Task.succeed 1", true)>]
[<InlineData("(other)", "other = 1\n\nmain = Task.succeed other", false)>]
[<InlineData("(main)", "main = 1 + \"a\"", false)>]
[<InlineData("(main)", "main = \"no program\"", false)>]
[<InlineData("(other)", "other = 1", false)>]
[<InlineData("(main)", "main { list } = Task.succeed (1 :: list)", false)>]
let ``a program that is wrong is not made`` exposed text isMade =
    let folder = Directory.CreateTempSubdirectory "dotelm-assembled"
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src")) |> ignore
        let text = $"module Main exposing {exposed}\n\nimport Task\n\n{text}\n"
        File.WriteAllText(Path.Combine(folder.FullName, "src", "Main.elm"), text)
        let isOk =
            try
                quickly folder.FullName Libraries.own (Assembled.Run "Main.main") |> snd |> Result.isOk
            // What is wrong with the project as a whole, such as its `main`, has no place in a file.
            with Host.Mistaken _ ->
                false
        Assert.Equal(isMade, isOk)
    finally
        folder.Delete true

let private levels =
    """module Tank.Types exposing (Level, Open, Unused)


type alias Level =
    { litres : Int, class : String }


type alias Open rest =
    { rest | litres : Int }


type alias Unused =
    { nobody : Int }
"""

let private tank =
    """module Tank exposing (Kind(..), Pair, Plain, both, plain, swapped)

import Tank.Types exposing (Level, Open)


type Kind
    = Full
    | Empty Level


type alias Plain =
    { kind : Kind, change : Int -> Int }


type alias Hidden =
    { secret : Int }


type alias Pair first second =
    { second : second, first : List first }


plain : Plain
plain =
    { kind = Full, change = (+) (hidden { secret = 1 }) }


hidden : Hidden -> Int
hidden { secret } =
    secret


both : Open { rest | class : String } -> Int
both { litres } =
    litres


swapped : Pair first (List second) -> Pair second (List first)
swapped { first, second } =
    { first = second, second = first }
"""

/// A type alias of a record that .NET code can meet is a class with that name, and others are not in the program.
[<Fact>]
let ``records have the names of their type aliases`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-assembled"
    try
        Directory.CreateDirectory(Path.Combine(folder.FullName, "src", "Tank")) |> ignore
        let write (name: string) (text: string) = File.WriteAllText(Path.Combine(folder.FullName, "src", name), text)
        write "Tank/Types.elm" levels
        write "Tank.elm" tank
        let _, made = quickly folder.FullName Libraries.own Assembled.Call
        let image = made |> Result.defaultWith (Diagnostics.text >> failwith)
        Assert.Empty(Generated.verify image)
        let running = Generated.Running image
        let named =
            [
                for kind in running.Assembly.GetTypes() do
                    if not (isNull (kind.GetMethod("op_Implicit", [| kind |]))) then
                        kind.FullName, [ for field in kind.GetProperties() -> field.Name ]
            ]
            |> List.sort
        Assert.Equal<(string * string list) list>(
            [
                "Tank+Pair", [ "first"; "second" ]
                "Tank+Plain", [ "change"; "kind" ]
                "Tank.Types+Level", [ "class"; "litres" ]
            ],
            named
        )
        let record = running.Assembly.GetType "Record_class_litres"
        Assert.Equal<string list>(
            [ "class"; "litres" ],
            [ for given in record.GetConstructors().[0].GetParameters() -> given.Name ]
        )
    finally
        folder.Delete true
