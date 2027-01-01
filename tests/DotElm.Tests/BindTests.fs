/// `dotelm bind`: Elm modules and their C#, written from a list of .NET methods.
module DotElm.Tests.BindTests

open System
open System.IO
open System.Text.Json.Nodes
open System.Threading
open DotElm
open DotElm.Core
open DotElm.Cli
open DotElm.Cli.Bind
open DotElm.Cli.Sources
open DotElm.Tests.Generated
open DotElm.Tests.Libraries
open Xunit

let private library = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../../examples/files/library"))
let private list = Path.Combine(library, "files.bind.json")
let private request () =
    match Bind.read (File.ReadAllText list) with
    | Ok request -> request
    | Error problem -> failwith problem
let private bindFiles = Bind.bind [ typeof<Example.Files.DecimalInteger>.Assembly ]

let private elmOf request =
    Bind.elmModule "files.bind.json" request (bindFiles request) |> Host.run |> Result.defaultWith failwith
let private only (functions: (string * string) list) = {
    request () with
        Functions =
            functions
            |> List.map (fun (elm, method) -> {
                Elm = elm
                Method = method
                Pure = false
                PureBecause = None
                Total = false
                NeverNull = false
                Effect = None
                Borrowed = false
            })
}

let private never (method: string) =
    Bind.bind [] (only [ "it", method ]) |> _.Calls |> List.exactlyOne |> Bind.whyItCanThrow

[<Theory>]
[<InlineData("System.Math.Max(System.Int64, System.Int64)")>]
[<InlineData("System.Math.Min(System.Double, System.Double)")>]
[<InlineData("System.Math.Sqrt(System.Double)")>]
[<InlineData("System.Double.IsNaN(System.Double)")>]
[<InlineData("System.String.IsNullOrEmpty(System.String)")>]
let ``a method is shown never to throw`` (method: string) = Assert.Equal(None, never method)

[<Theory>]
[<InlineData("System.Math.Abs(System.Int64)", "System.OverflowException")>]
[<InlineData("System.Math.Max(System.Int32, System.Int32)", "Int32")>]
[<InlineData("System.Int64.Parse(System.String)", "throw")>]
[<InlineData("System.String.Concat<System.String>(System.Collections.Generic.IEnumerable<System.String>)", "")>]
let ``a method that can throw says how`` (method: string, words: string) =
    match never method with
    | Some why -> Assert.Contains(words, why)
    | None -> failwith $"{method} can throw."

[<Fact>]
let ``dividing by any number can throw`` () =
    let divide = typeof<Math>.GetMethod("DivRem", [| typeof<int64>; typeof<int64> |])
    Assert.Equal(Some "Math.DivRem divides by what may be zero", Throws.find divide)

[<Fact>]
let ``a method that is said never to throw is looked into`` () =
    let said (method: string) =
        let request = only [ "it", method ]
        let request = {
            request with
                Functions = request.Functions |> List.map (fun it -> { it with Pure = true; Total = true })
        }
        Bind.doubts (Bind.bind [] request)
    Assert.Empty(said "System.Math.Max(System.Int64, System.Int64)")
    let _, doubt = said "System.Math.Abs(System.Int64)" |> List.exactlyOne
    Assert.StartsWith("it is said never to throw", doubt)
    Assert.Contains("System.OverflowException", doubt)

[<Fact>]
let ``bind rejects a pure claim that depends on the current culture`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-purity"
    try
        let path = Path.Combine(folder.FullName, "parse.bind.json")
        File.WriteAllText(
            path,
            """{
          "package": "demo/parse@1.0.0", "module": "Parse",
          "functions": [{"elm": "parse", "method": "System.Int32.Parse(System.String)",
                         "pure": true, "pureBecause": "only decimal digits"}]
        }"""
        )
        Assert.Equal(1, Bind.run [ path; "--library"; folder.FullName ])
        Assert.False(File.Exists(Path.Combine(folder.FullName, "Parse.Bound.cs")))
    finally
        folder.Delete true

[<Fact>]
let ``the example parses with fixed signs even when the current culture has other signs`` () =
    let before = Globalization.CultureInfo.CurrentCulture
    let changed = Globalization.CultureInfo.InvariantCulture.Clone() :?> Globalization.CultureInfo
    changed.NumberFormat.NegativeSign <- "~"
    try
        Globalization.CultureInfo.CurrentCulture <- changed
        Assert.Equal(-42, Int32.Parse("~42"))
        Assert.Equal(Int32.MinValue, Example.Files.DecimalInteger.Parse(" -2147483648 "))
        Assert.Throws<FormatException>(fun () -> Example.Files.DecimalInteger.Parse("~42") |> ignore) |> ignore
        let method = typeof<Example.Files.DecimalInteger>.GetMethod "Parse"
        Assert.Equal(Purity.Answer.Pure, Purity.inspect method)
    finally
        Globalization.CultureInfo.CurrentCulture <- before

[<Fact>]
let ``the example's files are what its list makes`` () =
    let request = request ()
    let bound = bindFiles request
    let elm, code = Bind.files library request
    Assert.Equal(elmOf request, File.ReadAllText elm)
    Assert.Equal(Bind.csharpFile "files.bind.json" request bound, File.ReadAllText code)
    // The command looks at the claims as well, and wants a reason where the code shows nothing.
    Assert.Equal(0, Bind.run [ list; "--library"; library; "--check" ])

/// What .NET itself does not have comes from what the library's project refers to, such as a NuGet package.
[<Fact>]
let ``a method is found in what the library's project refers to`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-bind"
    let path name = Path.Combine(folder.FullName, name)
    let write name (text: string) =
        Directory.CreateDirectory(Path.GetDirectoryName(path name)) |> ignore
        File.WriteAllText(path name, text)
    let bind method =
        write
            "it/it.bind.json"
            ("""{ "package": "demo/it@1.0.0", "module": "It", "functions": [ { "elm": "it", "pure": true, "method": """
             + "\""
             + method
             + "\" } ] }")
        Assert.Equal(0, Bind.run [ path "it/it.bind.json"; "--library"; path "it" ])
        File.ReadAllText(path "it/src/It.elm")
    try
        write
            "other/Other.csproj"
            """<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <TargetFramework>net10.0</TargetFramework>
    <Nullable>enable</Nullable>
  </PropertyGroup>
</Project>
"""
        write
            "other/Greeter.cs"
            "namespace Other.Things; public static class Greeter { public static string Greet(string name) => name; }"
        write
            "it/It.csproj"
            """<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <TargetFramework>net10.0</TargetFramework>
  </PropertyGroup>
  <ItemGroup>
    <ProjectReference Include="../other/Other.csproj" />
  </ItemGroup>
</Project>
"""
        Assert.Contains("it : String -> Result Failure String", bind "Other.Things.Greeter.Greet")
        Assert.Contains("there is no type Other.Things.Nobody", bind "Other.Things.Nobody.Greet")
    finally
        folder.Delete true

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
            "attributes : String -> Task Failure String"
            "same : Maybe String -> Maybe String -> String -> Task Failure Bool"
            "distinct : List (Maybe String) -> Result Failure (List String)"
            "merged : List ( String, Int ) -> Result Failure (List ( String, Int ))"
            "lookUp : List ( String, Int ) -> String -> Result Failure Int"
            "names : List (Maybe String) -> Task Failure Names"
            "topName : Names -> Task Failure String"
            "variable : String -> Task Failure (Maybe String)"
            "reader : String -> Task Failure Reader"
            "readLine : Reader -> Task Failure (Maybe String)"
            "closeReader : Reader -> Task Failure ()"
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
            "generic", "System.Array.Empty"
        ]
        |> Bind.bind []
        |> _.Refused
        |> List.map (fun (wanted, why) -> wanted.Elm, why)
    Assert.Equal<(string * string) list>(
        [
            "parse", "result is passed by reference"
            "max", (snd refused[1])
            "watcher", "it makes a System.IO.FileSystemWatcher, which has no Elm type: name it under \"types\""
            "missing", "there is no type System.IO.Nowhere"
            "generic", "it is generic, so give its types, as in Empty<System.String>"
        ],
        refused
    )
    Assert.StartsWith("Max has overloads, so give its parameter types: ", snd refused[1])

[<Fact>]
let ``a pure method may not be async or stoppable or give nothing`` () =
    let listedPure (elm, method) = {
        Elm = elm
        Method = method
        Pure = true
        PureBecause = None
        Total = false
        NeverNull = false
        Effect = None
        Borrowed = false
    }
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
        |> Bind.bind []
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


same : String -> Task x (Result String Bool)
same comparison =
    Files.same (Just "A") (Just "a") comparison
        |> Task.map Ok
        |> Task.onError (Files.failureName >> Err >> Task.succeed)


pairs : List ( String, Int )
pairs =
    [ ( "a", 1 ), ( "b", 2 ) ]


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
                |> Task.andThen (\_ -> Files.attributes path |> failed)
                |> Task.map (\found -> List.member found [ "Normal", "Archive" ])
                |> Task.andThen (expect "attributes" True)
                |> Task.andThen (\_ -> same "OrdinalIgnoreCase" |> Task.andThen (expect "enum" (Ok True)))
                |> Task.andThen (\_ -> same "Ordinal" |> Task.andThen (expect "another" (Ok False)))
                |> Task.andThen
                    (\_ -> same "ordinal" |> Task.andThen (expect "no such name" (Err "System.ArgumentException")))
                |> Task.andThen
                    (\_ -> same "4" |> Task.andThen (expect "a number" (Err "System.ArgumentException")))
                |> Task.andThen
                    (\_ -> expect "distinct" (Ok [ "b" ]) (named (Files.distinct [ Just "b", Just "b" ])))
                |> Task.andThen (\_ -> expect "pairs" (Ok pairs) (named (Files.merged pairs)))
                |> Task.andThen
                    (\_ -> expect "twice" (Err "System.ArgumentException") (named (Files.merged (pairs ++ pairs))))
                |> Task.andThen
                    (\_ -> expect "last" (Ok 3) (named (Files.lookUp (pairs ++ [ ( "a", 3 ) ]) "a")))
                |> Task.andThen (\_ -> Files.names [ Just "x", Just "y" ] |> Task.andThen Files.topName |> failed)
                |> Task.andThen (expect "generic class" "y")
                |> Task.andThen (\_ -> missing (path ++ ".missing"))
                |> Task.andThen (expect "missing" "System.IO.FileNotFoundException")
                |> Task.andThen (\_ -> Files.variable "DOTELM_BIND_TEST_NEVER_SET" |> failed)
                |> Task.andThen (expect "variable" Nothing)
                |> Task.andThen (\_ -> Files.reader "a\nb" |> failed)
                |> Task.andThen
                    (\reader ->
                        Task.sequence (List.repeat 3 (Files.readLine reader |> failed))
                            |> Task.andThen (expect "lines" [ Just "a", Just "b", Nothing ])
                            |> Task.andThen (\_ -> Files.closeReader reader |> failed)
                            |> Task.andThen (\_ -> Files.closeReader reader |> failed)
                            |> Task.andThen (\_ -> Files.readLine reader |> Task.map (\_ -> "") |> failed)
                            |> Task.onError (String.words >> List.head >> Maybe.withDefault "" >> Task.succeed)
                    )
                |> Task.andThen (expect "closed" "System.ObjectDisposedException")
                |> Task.andThen (\_ -> expect "extension" (Ok (Just ".txt")) (named (Files.extension (Just path))))
                |> Task.andThen (\_ -> expect "larger" 9 (Files.larger 3 9))
                |> Task.andThen (\_ -> expect "number" (Ok 42) (named (Files.toInt "42")))
                |> Task.andThen (\_ -> expect "not a number" (Err "System.FormatException") (named (Files.toInt "x")))
                |> Task.andThen
                    (\_ -> expect "too large" (Err "System.OverflowException") (named (Files.toInt "99999999999")))
"""

/// Builds and runs a program against the example's .NET code. A failed expectation is written to the error output.
let private runs (library: Native.Own) text =
    let image = Generated.finishedWith library [ source "Main" text ] "Main.main"
    use stop = new CancellationTokenSource(TimeSpan.FromSeconds 30.)
    Host.Run(Host.Load(new MemoryStream(image)), Services.None, stop.Token).GetAwaiter().GetResult()

let private writeLibrary (root: string) =
    let folder = Path.Combine(root, "files")
    Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
    folder

/// The library's files without its list, and with the generated module exposed, as only this test may see it.
let private withExposingFiles (action: Native.Own -> 'answer) =
    let root = Directory.CreateTempSubdirectory("dotelm-bind-")
    try
        let folder = writeLibrary root.FullName
        let manifest = File.ReadAllText(Path.Combine(library, "elm.json")).Replace("[\"Storage\"]", "[\"Files\"]")
        File.WriteAllText(Path.Combine(folder, "elm.json"), manifest)
        File.WriteAllText(
            Path.Combine(folder, "src", "Files.elm"),
            File.ReadAllText(Path.Combine(library, "src", "Files.elm"))
        )
        action (Libraries.withLibraries [ folder ] [ typeof<Example.Files.FilesBindings>.Assembly ])
    finally
        root.Delete true

[<Fact>]
let ``an Elm program uses what was bound, and every exception is a failure it can read`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-bind-"
    try
        withExposingFiles (fun ownLibrary -> Assert.Equal(0, runs ownLibrary (program folder.FullName)))
    finally
        folder.Delete true

[<Fact>]
let ``a program sees the library's own record, not the generated module`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-storage-"
    try
        let catalog = Libraries.withLibraries [ library ] [ typeof<Example.Files.FilesBindings>.Assembly ]
        let path = Path.Combine(folder.FullName, "note.txt")
        let app =
            $"""module Main exposing (main)

import Storage exposing (Storage)
import Task exposing (Task)


copy : Storage -> Task String (List String)
copy storage =
    storage.write "{path}" "kept"
        |> Task.andThen (\_ -> storage.read "{path}")
        |> Task.andThen (\_ -> storage.list "{folder.FullName}")


main : Task String ()
main =
    copy Storage.real
        |> Task.andThen (\found -> if found == [ "{path}" ] then Task.succeed () else Task.fail (Debug.toString found))
"""
        Assert.Equal(0, runs catalog app)
        // The public module Files of the platform is another one, and has no `combine`.
        let hidden =
            app.Replace("import Storage exposing (Storage)", "import Files\nimport Storage exposing (Storage)")
            + "\n\njoined =\n    Files.combine\n"
        Assert.Throws<exn>(fun () -> runs catalog hidden |> ignore) |> ignore
    finally
        folder.Delete true

[<Fact>]
let ``a library may not expose the module that dotelm bind writes`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-exposed-"
    try
        let folder = writeLibrary folder.FullName
        for file in [ "files.bind.json"; "src/Files.elm"; "src/Storage.elm" ] do
            File.Copy(Path.Combine(library, file), Path.Combine(folder, file))
        let manifest =
            File.ReadAllText(Path.Combine(library, "elm.json")).Replace("[\"Storage\"]", "[\"Storage\", \"Files\"]")
        File.WriteAllText(Path.Combine(folder, "elm.json"), manifest)
        let libraryOwn = Libraries.withLibraries [ folder ] [ typeof<Example.Files.FilesBindings>.Assembly ]
        let answer = Native.said nowhere.Value libraryOwn Project.Part.Everything [] "check" |> Host.run
        let message =
            match answer with
            | Ok text -> text
            | Error problem -> problem
        Assert.Contains("R020", message)
        Assert.Contains("exposed module Files, which dotelm bind writes from files.bind.json", message)
    finally
        folder.Delete true

/// What is wrong with the library when it has this exposed module beside the generated one, and a program uses it.
let private offering (text: string) =
    let folder = Directory.CreateTempSubdirectory("dotelm-offer-")
    try
        let folder = writeLibrary folder.FullName
        let manifest = File.ReadAllText(Path.Combine(library, "elm.json")).Replace("[\"Storage\"]", "[\"Offer\"]")
        File.WriteAllText(Path.Combine(folder, "elm.json"), manifest)
        for file in [ "files.bind.json"; "src/Files.elm" ] do
            File.Copy(Path.Combine(library, file), Path.Combine(folder, file))
        File.WriteAllText(Path.Combine(folder, "src", "Offer.elm"), text)
        let libraryOwn = Libraries.withLibraries [ folder ] [ typeof<Example.Files.FilesBindings>.Assembly ]
        let app = "module Main exposing (main)\n\nimport Offer\n\n\nmain : Int\nmain =\n    1\n"
        Libraries.errorsWith libraryOwn [ source "Main" app ]
        |> List.map (fun problem -> $"{problem.Path}:{problem.Range.Start.Line} {problem.Code} {problem.Found}")
    finally
        folder.Delete true

[<Fact>]
let ``no .NET type of a generated module is in what a library exposes`` () =
    let header exposed = $"module Offer exposing ({exposed})\n\nimport Files\n\n\n"
    let value = "open : List Files.Reader -> Int\nopen _ =\n    1\n"
    let found place name = [ $"files/src/Offer.elm:{place} R021 {name}, which shows Files.Reader" ]
    Assert.Equal<string list>(found 6 "open", offering (header "open" + value))
    Assert.Equal<string list>(
        found 6 "Handle",
        offering (header "Handle" + "type alias Handle =\n    { reader : Files.Reader }\n")
    )
    Assert.Equal<string list>(
        found 6 "Handle",
        offering (header "Handle(..)" + "type Handle\n    = Handle Files.Reader\n")
    )
    // Inside a type of the library's own, and in what is not exposed, it is nobody else's business.
    let wrapped = "type Handle\n    = Handle Files.Reader\n\n\n" + value
    Assert.Empty(offering (header "Handle" + wrapped))

[<Fact>]
let ``the effects a program can reach are listed with a place that uses them, and no others`` () =
    let listed text =
        withExposingFiles (fun libraryOwn ->
            let mainSource = source "Main" text
            match
                Native.assembly
                    nowhere.Value
                    libraryOwn
                    Project.Part.Program
                    [ (mainSource.Path, mainSource.Text) ]
                    "effects Main.main"
                |> Host.run
            with
            | Error problem -> failwith problem
            | Ok(Error _) -> failwith "The program has errors."
            | Ok(Ok(answer, _)) -> List.ofSeq ((JsonNode.Parse answer).AsArray()))
    let isClaim (item: JsonNode) = item["kind"].GetValue<string>() = "pure"
    let effects text = [
        for item in listed text |> List.filter (isClaim >> not) ->
            item["name"].GetValue<string>(),
            item["kind"].GetValue<string>() = "service",
            item["function"].GetValue<string>(),
            item["owner"].GetValue<string>(),
            item["line"].GetValue<int>()
    ]
    let header = "module Main exposing (main)\n\nimport Files\nimport Task\nimport Time\n\n\n"
    let unused = "\n\n\nunused =\n    Files.variable \"HOME\"\n"
    let main =
        "main =\n    Files.reader (Files.larger 1 2 |> String.fromInt) |> Task.andThen (\\_ -> Files.readText \"a\")"
    Assert.Equal<(string * bool * string * string * int) list>(
        [
            "System.IO.StringReader", false, "Files.reader", "Main.main", 9
            "files", false, "Files.readText", "Main.main", 9
        ],
        effects (header + main + unused)
    )
    let timed = effects (header + "main =\n    Time.now |> Task.map (\\_ -> Files.larger 1 2)\n")
    Assert.Equal<(string * bool) list>(
        [ "IClock", true ],
        timed |> List.map (fun (name, isService, _, _, _) -> name, isService)
    )
    // What the library says is pure is no effect, and is listed as what it is.
    let claimed = [
        for item in listed (header + main + unused) |> List.filter isClaim -> item["function"].GetValue<string>()
    ]
    Assert.Contains("Files.larger", claimed)
    Assert.DoesNotContain("Files.reader", claimed)

[<Fact>]
let ``a pure method cannot be given an effect`` () =
    let list =
        """{ "package": "a/b@1.0.0", "module": "M", "functions": """
        + """[ { "elm": "f", "method": "X.Y", "pure": true, "effect": "files" } ] }"""
    match Bind.read list with
    | Error problem -> Assert.Equal("f is listed as pure, so it has no effect", problem)
    | Ok _ -> failwith "the list was accepted"

[<Fact>]
let ``something to close is not pure and is not bound inside a collection`` () =
    let request = {
        only [
            "lines", "System.IO.StringReader.ReadLine"
            "all",
            "System.Threading.Tasks.Task.WhenAll(System.Collections.Generic.IEnumerable<System.Threading.Tasks.Task>)"
        ] with
            Types = [ "Reader", "System.IO.StringReader"; "Job", "System.Threading.Tasks.Task" ]
    }
    let request = {
        request with
            Functions = request.Functions |> List.map (fun one -> { one with Pure = one.Elm = "lines" })
    }
    Assert.Equal<string list>(
        [
            "it uses a System.IO.StringReader, which can be closed, so it cannot be pure"
            "it has a collection of System.Threading.Tasks.Task, which have to be closed one by one"
        ],
        (Bind.bind [] request).Refused |> List.map snd
    )

[<Fact>]
let ``the list says what is shared and what is borrowed`` () =
    let json =
        """{ "package": "a/b@1.0.0", "module": "M","""
        + """ "types": { "Http": { "class": "System.Net.Http.HttpClient", "shared": true },"""
        + """ "In": "System.IO.TextReader" },"""
        + """ "functions": [ { "elm": "client", "method": "System.Net.Http.HttpClient..ctor()" },"""
        + """ { "elm": "input", "method": "System.Console.get_In", "borrowed": true } ] }"""
    let request = Bind.read json |> Result.defaultWith failwith
    let code = Bind.csharpFile "m.json" request (Bind.bind [] request)
    Assert.Contains("typeof(Handle<global::System.Net.Http.HttpClient>)", code)
    Assert.Contains("Sharing.Together", code)
    Assert.Contains("Bound.Borrow(Bound.NotNull(global::System.Console.In, ", code)
