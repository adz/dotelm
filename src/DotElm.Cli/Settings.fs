/// What a project says in its dotelm.json, beside elm.json.
module DotElm.Cli.Settings

open System.IO
open System.Text.Json
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Cli.Sources

/// What two imports of one name mean.
[<RequireQualifiedAccess>]
type RepeatedImports =
    | Refused
    /// As in the official compiler: naming a type or an operator replaces what the name meant.
    | LastCounts

/// What `dotelm check` does about a signature or a `needs` that is not written.
[<RequireQualifiedAccess>]
type Unwritten =
    | Refused
    | Warned
    | NotAsked

type Settings = {
    /// The folders of the libraries, as whole paths.
    Libraries: string list
    RepeatedImports: RepeatedImports
    Unwritten: Unwritten
}

let private name = "dotelm.json"

let private none = { Libraries = []; RepeatedImports = RepeatedImports.Refused; Unwritten = Unwritten.Refused }

let private parse (path: string) (text: string) : Result<Settings, string> =
    try
        use document = JsonDocument.Parse text
        let read (settings: Settings) (part: JsonProperty) =
            match part.Name with
            | "libraries" ->
                Ok {
                    settings with
                        Libraries = [
                            for folder in part.Value.EnumerateArray() ->
                                Path.GetFullPath(folder.GetString(), Path.GetDirectoryName(Path.GetFullPath path))
                        ]
                }
            | "repeatedImports" ->
                match part.Value.GetString() with
                | "error" -> Ok { settings with RepeatedImports = RepeatedImports.Refused }
                | "warn" -> Ok { settings with RepeatedImports = RepeatedImports.LastCounts }
                | other -> Error $"{path}: \"repeatedImports\" is \"error\" or \"warn\", not \"{other}\"."
            | "missingLines" ->
                match part.Value.GetString() with
                | "error" -> Ok { settings with Unwritten = Unwritten.Refused }
                | "warn" -> Ok { settings with Unwritten = Unwritten.Warned }
                | other -> Error $"{path}: \"missingLines\" is \"error\" or \"warn\", not \"{other}\"."
            | name ->
                Error(
                    $"{path}: \"{name}\" means nothing here. "
                    + "It can only have \"libraries\", \"repeatedImports\" and \"missingLines\"."
                )
        (Ok none, document.RootElement.EnumerateObject())
        ||> Seq.fold (fun settings part -> settings |> Result.bind (fun settings -> read settings part))
    with
    | :? JsonException as error -> Error $"{path}: {error.Message}"
    | :? System.InvalidOperationException ->
        Error(
            $"{path}: it must be like {{ \"libraries\": [ \"../plant\" ], \"repeatedImports\": \"warn\" }}, "
            + "with the folders as text."
        )

let read (project: string) : Flow<Host, string, Settings> = flow {
    let path = Path.Combine(project, name)
    let! there = FileSystem.fileExists path |> Flow.mapError string
    if there then
        let! text = FileSystem.readAllText path |> Flow.mapError string
        let! settings = parse path text
        for folder in settings.Libraries do
            let! there = FileSystem.directoryExists folder |> Flow.mapError string
            if not there then return! Error $"{path}: there is no folder {folder}."
        return settings
    else
        return none
}
