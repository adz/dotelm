/// Small programs beside the libraries that come with the tool, for the compiler as it is now.
module DotElm.Tests.Libraries

open System
open System.IO
open System.Linq
open System.Reflection
open System.Text.RegularExpressions
open Axial
open DotElm.Cli
open DotElm.Cli.Sources

/// Does the work for all of these side by side, and gives the results in their order. Not for more of them at once than
/// half the processors: work that waits would take every thread of the pool, and what other tests wait for would come
/// seconds too late.
let sideBySide (work: 'A -> 'B) (items: 'A seq) : 'B list =
    let atOnce = max 1 (Environment.ProcessorCount / 2)
    items.AsParallel().AsOrdered().WithDegreeOfParallelism(atOnce).Select work |> List.ofSeq

let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../.."))

/// The compiler as a program. Making it takes half a minute, so all tests wait for the same one.
let quickCompiler = lazy (Native.compilerWith "-O0" |> Host.run |> Result.defaultWith failwith)

/// The project has the libraries that come with the tool, and may import from every package.
let own: Native.Own = {
    RepeatedImports = Settings.RepeatedImports.Refused
    Unwritten = Settings.Unwritten.NotAsked
    Folders = []
    Code = []
    Listed = None
    IsLibrary = false
}

/// The same with the libraries in these folders, and their .NET code.
let withLibraries folders (code: Assembly list) = { own with Folders = folders; Code = code }

/// A project without files of its own. What a test compiles goes to the compiler beside it.
let nowhere =
    lazy
        (quickCompiler.Force() |> ignore
         let folder = Directory.CreateTempSubdirectory("dotelm-nowhere-").FullName
         AppDomain.CurrentDomain.ProcessExit.Add(fun _ -> Directory.Delete(folder, true))
         folder)

/// An application module with this name.
let source name text : SourceFile = {
    Id = { Package = "app"; Name = List.ofArray ((name: string).Split '.') }
    Path = "src/" + name.Replace('.', '/') + ".elm"
    Text = text
}

/// A module with rules, which is read from `checks`.
let rules name text = { source name text with Path = "checks/" + (name: string).Replace('.', '/') + ".elm" }

/// An application module, named by its own header.
let moduleOf (text: string) : SourceFile =
    let header = Regex.Match(text, @"^(?:port |foreign |effect )?module\s+([\w.]+)", RegexOptions.Multiline)
    if not header.Success then failwith "There is no line that names the module."
    source header.Groups[1].Value text

let textsOf (sources: SourceFile list) = sources |> List.map (fun source -> source.Path, source.Text)

/// What the compiler answers to a wish about these modules. With an error in them, `Told.read` reads the answer.
let said (library: Native.Own) (sources: SourceFile list) (wish: string) : string =
    Native.said nowhere.Value library Project.Part.Everything (textsOf sources) wish
    |> Host.run
    |> Result.defaultWith failwith

/// The errors in these modules.
let errorsWith library sources : Diagnostic list = said library sources "check" |> Told.read
let errorsOf sources = errorsWith own sources

/// The project that these modules make as a finished .NET program. `main` is what it runs.
let programWith (library: Native.Own) (sources: SourceFile list) (main: string) : Result<byte array, Diagnostic list> =
    let folder = Directory.CreateTempSubdirectory "dotelm-finished-"
    try
        for source in sources do
            let path = Path.Combine(folder.FullName, source.Path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, source.Text)
        quickCompiler.Force() |> ignore
        Assembled.build id "Program" folder.FullName library sources (Assembled.Run main)
    finally
        folder.Delete true

/// The same, loaded. It fails with the errors when there are any.
let loadedWith library sources main : DotElm.ElmImage =
    programWith library sources main
    |> Result.defaultWith (Diagnostics.text >> failwith)
    |> fun image -> DotElm.Host.Load(new MemoryStream(image))
