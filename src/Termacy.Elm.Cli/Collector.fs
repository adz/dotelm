/// The compiler is three times slower on a large edit without .NET's server garbage collector, which its settings ask for.
/// An environment variable overrides those settings, and some shells set it for ordinary builds.
module Termacy.Elm.Cli.Collector

open System
open System.Collections
open System.Runtime
open System.Runtime.InteropServices

[<DllImport("libc", SetLastError = true)>]
extern int private execve(string path, string[] arguments, string[] environment)

let private chooses (name: string) =
    name.Equals("DOTNET_gcServer", StringComparison.OrdinalIgnoreCase)
    || name.Equals("COMPlus_gcServer", StringComparison.OrdinalIgnoreCase)

/// Starts this process again without the variable, in its own place: the same process, input and output. Call it before
/// anything else. Where that cannot be done it goes on, only slower.
let ensure () =
    let variables =
        [ for item in Environment.GetEnvironmentVariables() |> Seq.cast<DictionaryEntry> ->
              string item.Key, string item.Value ]

    if
        not GCSettings.IsServerGC
        && Environment.ProcessorCount > 1
        && not (OperatingSystem.IsWindows())
        && variables |> List.exists (fst >> chooses)
    then
        let path = Environment.ProcessPath
        // The first of these is the assembly. `dotnet` needs it, and the program's own executable does not.
        let given = Environment.GetCommandLineArgs() |> List.ofArray

        let given =
            if IO.Path.GetFileNameWithoutExtension path = "dotnet" then
                given
            else
                given.Tail

        let kept =
            [| for name, value in variables do
                   if not (chooses name) then
                       $"{name}={value}" |]

        execve (path, Array.ofList (path :: given @ [ null ]), Array.append kept [| null |])
        |> ignore
