/// Makes a finished .NET program of what the compiler writes.
module DotElm.Cli.Assembled

open System
open System.Collections.Generic
open System.IO
open System.Reflection
open System.Security.Cryptography
open System.Text
open Axial
open Axial.FileSystem
open DotElm.Assembling
open DotElm.Cli.Sources

/// What a program is for.
type Purpose =
    /// To run this value.
    | Run of string
    /// To be called by other .NET code, which can use all that the modules expose.
    | Call

let private wanted purpose =
    match purpose with
    | Run main -> $"dotnet {main}"
    | Call -> "dotnet"

/// The file for the text that the compiler wrote. `place` gives a debugger the file of a source path.
let image
    (place: string -> string)
    name
    (folders: string list)
    (assemblies: Assembly list)
    (sources: SourceFile list)
    (text: string)
    =
    let texts = Dictionary<string, string>()
    for source in sources do
        texts[source.Path] <- source.Text
    let textOf path =
        match texts.TryGetValue path with
        | true, text -> text
        // Any other is of a library: a package, one that comes with the tool, or one in a folder of the user.
        | _ ->
            let beside =
                folders
                |> List.tryFind (fun folder ->
                    path.StartsWith(Path.GetFileName(Path.GetFullPath folder) + "/", StringComparison.Ordinal))
                |> Option.map (fun folder -> Path.GetDirectoryName(Path.GetFullPath folder))
            // Tests have some files of the test library in another form.
            let forTests = path.Replace("vendor/elm-explorations-test/src/", "verification-tests/")
            [
                yield Path.Combine(Project.libraries, forTests)
                yield Path.Combine(Project.libraries, path)
                yield Path.Combine(Project.libraries, "packages", path)
                yield Path.Combine(Project.libraries, "test-packages", path)
                yield! beside |> Option.toList |> List.map (fun root -> Path.Combine(root, path))
            ]
            |> List.map FileSystem.readAllText
            |> List.reduce (fun first next -> first |> Flow.recover (fun _ -> next))
            |> Host.run
            |> Result.defaultWith (string >> failwith)
    let sourceOf (path: string) =
        // The compiler makes these modules itself, so there is no file with its text.
        let isMade = path.StartsWith("Generated/", StringComparison.Ordinal)
        Source(place path, (if isMade then [||] else SHA256.HashData(Encoding.UTF8.GetBytes(textOf path))))
    let libraries = typeof<DotElm.ElmImage>.Assembly :: assemblies |> List.distinct |> List.toArray
    Assembler.Write(name, text, libraries, sourceOf)

/// Writes a file that nobody wants, from what the compiler wrote for the example shop.
let internal writeSample () =
    use sample = Assembly.GetExecutingAssembly().GetManifestResourceStream "warm.txt"
    use reader = new StreamReader(sample, Encoding.UTF8)
    let known = Native.knownAssemblies |> Host.run |> Result.defaultWith failwith
    let libraries = typeof<DotElm.ElmImage>.Assembly :: known |> List.distinct |> List.toArray
    Assembler.Write("Sample", reader.ReadToEnd(), libraries, (fun path -> Source(path, [||])))

/// .NET takes some 90 ms to write its first file and 2 for the next, because it has to load and compile the code that
/// does it. So the sample is written while the compiler works, which is another program. Nothing depends on it.
let private warmed =
    lazy
        (try
            writeSample () |> ignore
         with _ ->
             ())

/// A program, or the errors in the project. What else can go wrong has nothing to do with the project.
let private made place name project (library: Native.Own) sources part texts wanted (textIn: string -> string) =
    let compiled () = Native.assembly project library part texts wanted |> Host.run
    match OwnThreads.both compiled warmed.Force |> fst with
    | Ok(Ok(answer, assemblies)) ->
        let text = textIn answer
        let image = Timing.step "writing the file" (fun () -> image place name library.Folders assemblies sources text)
        Ok(image, text)
    | Ok(Error(Native.Mistake reason)) -> raise (Host.Mistaken reason)
    | Ok(Error refusal) -> Error refusal
    | Error reason -> raise (Host.GivenUp reason)

let private orErrors (answer: Result<byte array * string, Native.Refusal>) : Result<byte array, Diagnostic list> =
    match answer with
    | Ok(image, _) -> Ok image
    | Error(Native.Errors errors) -> Error errors
    | Error Native.HasRules -> invalidOp "Only tests are refused for the rules of a project."
    | Error(Native.Mistake reason) -> raise (Host.Mistaken reason)

/// The program, or the errors in it.
let build place name project (library: Native.Own) sources purpose =
    made place name project library sources Project.Part.Program [] (wanted purpose) id |> orErrors

/// The program with modules that only this question needs, or with texts that an editor has not saved. Every exposed
/// function can be called in it. `sources` has those texts too.
let withTexts name project (library: Native.Own) sources texts =
    made id name project library sources Project.Part.Program texts "dotnet" id |> orErrors

/// The same with conditions and invariants watched while it runs, for replay.
let watched name project (library: Native.Own) sources texts =
    made id name project library sources Project.Part.Program texts "dotnet --watched" id |> orErrors

/// A value that holds tests, as the compiler tells about it before the program that runs them.
type Test = {
    /// Nothing runs it.
    IsUnused: bool
    /// An edit cannot matter to it, so it is not in the program.
    IsSame: bool
    Id: string
    Path: string
    Range: SourceRange
}

let private testOf (line: string) =
    let parts = line.Split ' '
    let numbers = parts[2].Split ',' |> Array.map int
    {
        IsUnused = parts[1] = "unused"
        IsSame = parts[1] = "same"
        Id = parts[3]
        // A folder can have a space in its name.
        Path = String.concat " " parts[4..]
        Range = {
            Start = { Offset = numbers[0]; Line = numbers[1]; Column = numbers[2] }
            End = { Offset = numbers[3]; Line = numbers[4]; Column = numbers[5] }
        }
    }

/// The tests that the compiler tells of before the program that runs them, and the text of that.
let testsIn (text: string) : Test list * string =
    let mutable start = 0
    let found = [
        while text.AsSpan(start).StartsWith ".test " do
            let finish = text.IndexOf('\n', start)
            testOf (text.Substring(start, finish - start))
            start <- finish + 1
    ]
    found, text.Substring start

/// A program that runs tests, with `Test.DotElm.program` as its value, then its text, from which `Reach` says what each
/// test can get to, and the tests.
type Tests = { Image: byte array; Text: string; Tests: Test list }

/// The program that runs the project's tests. With `unlessRules` there is none when the project has something to prove.
let tests place name project (library: Native.Own) unlessRules sources : Result<Tests, Native.Refusal> =
    let mutable found = []
    let split answer =
        let tests, text = testsIn answer
        found <- tests
        text
    let wanted = if unlessRules then "tests --unless-rules" else "tests"
    made place name project library sources Project.Part.Everything [] wanted split
    |> Result.map (fun (image, text) -> { Image = image; Text = text; Tests = found })

/// The same of what a compiler that stays answered after an edit. When the edit matters to no test, there is no
/// program.
let testsAfter name (library: Native.Own) assemblies sources answer : Tests =
    let tests, text = testsIn answer
    let write () = Timing.step "writing the file" (fun () -> image id name library.Folders assemblies sources text)
    { Image = (if text = "" then [||] else write ()); Text = text; Tests = tests }
