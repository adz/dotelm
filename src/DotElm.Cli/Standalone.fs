/// `build --as exe`: a program that needs nothing on the computer that it runs on. The .NET SDK makes it, from a small
/// project of ours in obj/ that starts the compiled Elm.
module DotElm.Cli.Standalone

open System
open System.IO
open System.Reflection
open System.Runtime.InteropServices
open Axial
open Axial.FileSystem
open Axial.Telemetry
open DotElm.Cli.Host
open DotElm.Programs

/// When the machine code is made: while the program runs, with all of .NET inside, or before, by .NET's own compiler.
[<RequireQualifiedAccess>]
type Kind =
    | WithDotnet
    | AheadOfTime

/// The name of the Elm assembly. The program itself has that of the file, which can be anything else.
[<Literal>]
let Image = "DotElm.Image"

/// The functions of an assembly that add its services.
let private adding (assembly: Assembly) = [
    for kind in assembly.GetExportedTypes() do
        for method in kind.GetMethods() do
            if method.IsDefined(typeof<DotElm.AddsServicesAttribute>, false) then method
]

/// The same as C# calls them. Named here, so nothing is looked up when the program runs, and .NET's native compiler
/// keeps them.
let private adders (assembly: Assembly) =
    adding assembly
    |> List.map (fun method -> $"global::{method.DeclaringType.FullName.Replace('+', '.')}.{method.Name}")

/// Whether an assembly adds a service whose type is another's, as the disk of dotelm is that of Axial too.
let private adds (service: Type) (assembly: Assembly) =
    (DotElm.Services.None.With<DotElm.Core.IClock>(DotElm.Core.SystemClock()), adding assembly)
    ||> List.fold (fun services add -> add.Invoke(null, [| services |]) :?> DotElm.Services)
    |> _.Has(service)

/// The assemblies with the code that this program calls, and with the services that it asks for.
let private usedBy (image: byte array) (known: Assembly list) =
    let program = DotElm.Host.Load(new MemoryStream(image))
    let named = program.GetType().Assembly.GetReferencedAssemblies() |> Array.map _.FullName |> Set.ofArray
    let asked = program.Needs |> Array.map _.Service |> Array.distinct
    let isKnown (service: Type) = List.contains service.Assembly known
    let ofOthers = asked |> Array.filter (isKnown >> not)
    known
    |> List.filter (fun one ->
        named.Contains one.FullName
        || Array.exists (fun (service: Type) -> service.Assembly = one) asked
        || Array.exists (fun service -> adds service one) ofOthers)

let private has (kind: Type) (used: Assembly list) = List.contains kind.Assembly used

/// As `dotelm run` does it, with settings.json beside the program.
let private settings =
    """services = services.With<DotElm.Start.ISettings>(new Settings());
"""

let private settingsType =
    """
sealed class Settings : DotElm.Start.ISettings
{
    const string Prefix = "SETTING_";

    public DotElm.Start.Given Given()
    {
        var file = Path.Combine(AppContext.BaseDirectory, "settings.json");
        var text = File.Exists(file) ? FSharpOption<string>.Some(File.ReadAllText(file)) : null;
        var variables =
            from DictionaryEntry one in Environment.GetEnvironmentVariables()
            where ((string)one.Key).StartsWith(Prefix, StringComparison.Ordinal)
            select Tuple.Create(((string)one.Key)[Prefix.Length..], (string)one.Value);
        return new(file, text, ListModule.OfSeq(variables));
    }
}
"""

/// Such a program has no methods that its stack could name, and this does without them.
let private namesOfCalls =
    "DotElm.ElmFault.NameOf = frame => System.Diagnostics.DiagnosticMethodInfo.Create(frame) is { } method\n"
    + "    ? (method.DeclaringTypeName, method.DeclaringAssemblyName, method.Name) : default;\n"

let private start kind (used: Assembly list) =
    let services =
        used |> List.collect adders |> List.map (fun add -> $"services = {add}(services);\n") |> String.concat ""
    let arguments =
        if has typeof<DotElm.Terminal.ITerminal> used then "DotElm.Terminal.ThisTerminal.Arguments = args;\n" else ""
    let hasSettings = has typeof<DotElm.Start.ISettings> used
    String.concat "" [
        "using System;\nusing System.Collections;\nusing System.IO;\nusing System.Linq;\n"
        "using Microsoft.FSharp.Collections;\nusing Microsoft.FSharp.Core;\n\n"
        (if kind = Kind.AheadOfTime then namesOfCalls else "")
        arguments
        "var services = DotElm.Services.None.With<DotElm.Core.IClock>(new DotElm.Core.SystemClock());\n"
        services
        (if hasSettings then settings else "")
        "return DotElm.Host.RunToEnd(new Image(), services);\n"
        (if hasSettings then settingsType else "")
    ]

/// `own` are the files of the project's libraries and of what those need.
let private projectFile name kind (used: Assembly list) (own: string list) =
    let escaped (text: string) = Security.SecurityElement.Escape text
    let tool = AppContext.BaseDirectory
    let platform =
        [ "DotElm.Core"; "DotElm.Runtime"; "DotElm.Tasks"; "Axial*"; "FSharp.Core" ]
        |> List.map (fun file -> Path.Combine(tool, file + ".dll"))
    let ofTool = used |> List.map _.Location |> List.filter (fun path -> Path.GetDirectoryName path + "/" = tool)
    let reference (path: string) = $"    <Reference Include=\"{escaped path}\" />"
    let references = Image + ".dll" :: platform @ ofTool @ own |> List.distinct |> List.map reference
    let web =
        if has typeof<DotElm.Web.IListen> used || not own.IsEmpty then
            "\n    <FrameworkReference Include=\"Microsoft.AspNetCore.App\" />"
        else
            ""
    let how =
        match kind with
        | Kind.AheadOfTime -> "<PublishAot>true</PublishAot>"
        | Kind.WithDotnet -> "<SelfContained>true</SelfContained>\n    <PublishSingleFile>true</PublishSingleFile>"
    $"""<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net{Environment.Version.Major}.0</TargetFramework>
    <RuntimeIdentifier>{RuntimeInformation.RuntimeIdentifier}</RuntimeIdentifier>
    <AssemblyName>{escaped name}</AssemblyName>
    <EnableDefaultCompileItems>false</EnableDefaultCompileItems>
    <ImplicitUsings>disable</ImplicitUsings>
    <DebugType>none</DebugType>
    <AllowedReferenceRelatedFileExtensions>none</AllowedReferenceRelatedFileExtensions>
    <SatelliteResourceLanguages>en</SatelliteResourceLanguages>
    <!-- Elm has no cultures, and a small system has none either. -->
    <InvariantGlobalization>{(if own.IsEmpty then "true" else "false")}</InvariantGlobalization>
    <!-- The libraries of the tool are compiled for this processor already. -->
    <NoWarn>$(NoWarn);CS8012</NoWarn>
    {how}
  </PropertyGroup>
  <ItemGroup>
    <Compile Include="Program.cs" />
{String.concat "\n" references}{web}
  </ItemGroup>
</Project>
"""

/// The assemblies of the project's own libraries, with all that lies beside them and does not come with the tool.
let private filesOf (own: Assembly list) = flow {
    let folders = own |> List.map (fun one -> Path.GetDirectoryName one.Location) |> List.distinct
    let! found =
        folders |> Flow.traverse (fun folder -> FileSystem.getFiles folder "*.dll" SearchOption.TopDirectoryOnly)
    let! comes = FileSystem.getFiles AppContext.BaseDirectory "*.dll" SearchOption.TopDirectoryOnly
    let comes = comes |> Array.map Path.GetFileName |> Set.ofArray
    return
        found
        |> Array.concat
        |> List.ofArray
        |> List.filter (fun path -> not (comes.Contains(Path.GetFileName path)))
        |> List.distinctBy Path.GetFileName
}

let private refused (reason: string) =
    if reason.Contains "No .NET SDKs were found" || reason.Contains "SDK was not found" then
        "A program for `--as exe` is made with the .NET SDK, and there is none that can be used. "
        + "Install it from https://dotnet.microsoft.com/download."
    elif reason.Contains "Platform linker" then
        "`--aot` needs gcc or clang, and neither was found. Install one, as with `sudo dnf install gcc` or "
        + "`sudo apt install gcc`."
    else
        $"The .NET SDK could not make the program:\n{reason}"

/// `Money.dll: Assembly 'Money' produced trim warnings.`, for the project's own code. What comes with the tool is tried
/// here, and says nothing of use.
let private warned (line: string) =
    match line.IndexOf " : warning IL" with
    | -1 -> None
    | _ when line.StartsWith(AppContext.BaseDirectory, StringComparison.Ordinal) -> None
    | at ->
        let said = line.Substring(line.IndexOf(": ", at + 3) + 2)
        let project = said.LastIndexOf " ["
        let said = if project < 0 then said else said.Substring(0, project)
        Some $"{Path.GetFileName(line.Substring(0, at))}: {said}"

/// Makes the program from the compiled Elm, and gives what .NET warns of: parts that may not work ahead of time.
let make (project: string) kind (known: Assembly list) (own: Assembly list) (image: byte array) (out: string) =
    let folder = Path.Combine(Path.GetFullPath project, "obj", "dotelm", "exe")
    let at (name: string) = Path.Combine(folder, name)
    let used = usedBy image known
    let own = own |> List.filter (fun one -> List.contains one used)
    let name = Path.GetFileName out
    flow {
        do! FileSystem.createDirectory folder |> Flow.mapError string
        let! files = filesOf own |> Flow.mapError string
        do! FileSystem.writeAllBytes (at (Image + ".dll")) image |> Flow.mapError string
        let texts = [
            "Program.cs", start kind used
            "Program.csproj", projectFile name kind used files
            // So that those of folders above this one have no say.
            "Directory.Build.props", "<Project />\n"
            "Directory.Build.targets", "<Project />\n"
            "Directory.Packages.props", "<Project />\n"
        ]
        for file, text in texts do
            do! FileSystem.writeAllText (at file) text |> Flow.mapError string
        let made, noted = at "made", at "warnings.txt"
        let arguments = [
            "publish"
            "Program.csproj"
            "-c:Release"
            "-nologo"
            "-v:quiet"
            $"-o:{made}"
            // With a question, what goes wrong comes among the errors.
            "-getProperty:PublishDir"
            $"-flp:WarningsOnly;NoSummary;Verbosity=quiet;LogFile={noted}"
        ]
        do!
            Tools.run "dotnet" arguments folder ""
            |> Flow.map ignore
            |> Flow.mapError (function
                | Tools.Problem.NotStarted reason
                | Tools.Problem.Refused reason
                | Tools.Problem.Interrupted reason -> refused reason)
            |> Activity.traceOn Timing.source "the .NET SDK"
        do! FileSystem.createDirectory (Path.GetDirectoryName(Path.GetFullPath out)) |> Flow.mapError string
        do! FileSystem.moveFile (Path.Combine(made, name)) out true |> Flow.mapError string
        let! warnings = FileSystem.readAllLines noted |> Flow.mapError string
        return warnings |> List.ofArray |> List.choose warned |> List.distinct
    }
