/// `dotelm install`: names a package in the project's elm.json, so that the project may import from it.
module DotElm.Cli.Install

open System.IO
open System.Text.Json
open System.Text.Json.Nodes
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Cli.Sources

/// The packages that come with the tool, by name with their versions. A project's tests use the others.
let private known: Flow<Host, string, Map<string, string> * Map<string, string>> = flow {
    let! elm = Catalogs.packages Project.libraries [ "library-signatures" ]
    let! own = Libraries.official |> Flow.traverse Catalogs.package
    let! forTests = Catalogs.packages Project.libraries [ "verification-signatures"; "verification-tests" ]
    let! ownForTests = Libraries.officialForTests |> Flow.traverse Catalogs.package
    let andOwn packages others =
        packages |> List.choose id |> List.fold (fun all (name, version) -> Map.add name version all) others
    let always = andOwn own elm
    let forTests = andOwn ownForTests forTests
    return always, forTests |> Map.filter (fun name _ -> not (always.ContainsKey name))
}

let private options =
    JsonSerializerOptions(
        WriteIndented = true,
        IndentSize = 4,
        Encoder = System.Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping
    )

/// The part of an elm.json with this name, which is made when it is not there.
let private part (name: string) (from: JsonObject) =
    match from[name] with
    | :? JsonObject as found -> found
    | _ ->
        let made = JsonObject()
        from[name] <- made
        made

/// The text of an elm.json that has these packages too, each with its version. Those of `forTests` are for tests only.
let added (always: Map<string, string>) (forTests: Map<string, string>) (names: string list) (manifest: string) =
    try
        let root = (JsonNode.Parse manifest).AsObject()
        let isPackage = not (isNull root["type"]) && root["type"].GetValue<string>() = "package"
        let add name =
            let kind, version =
                match Map.tryFind name always with
                | Some version -> "dependencies", Some version
                | None -> "test-dependencies", Map.tryFind name forTests
            match version with
            | None ->
                let there = String.concat ", " (Seq.append always.Keys forTests.Keys)
                Error $"There is no package {name}. These can be installed: {there}."
            | Some version when isPackage ->
                let next = $"{int (version.Split('.')[0]) + 1}.0.0"
                (part kind root)[name] <- JsonValue.Create $"{version} <= v < {next}"
                Ok()
            | Some version ->
                (root |> part kind |> part "direct")[name] <- JsonValue.Create version
                Ok()
        (Ok(), names)
        ||> List.fold (fun result name -> result |> Result.bind (fun () -> add name))
        |> Result.map (fun () -> root.ToJsonString options + "\n")
    with
    | :? JsonException as problem -> Error $"elm.json is not JSON: {problem.Message}"
    | :? System.InvalidOperationException -> Error "elm.json is not like those that Elm writes."

let private install project names : Flow<Host, string, unit> = flow {
    let path = Path.Combine(project, "elm.json")
    let! manifest = FileSystem.readAllText path |> Flow.mapError string
    let! always, forTests = known
    let! text = added always forTests names manifest
    do! Replacing.text path text
    for name in names do
        Say.line $"{path} lists {name} now."
}

let run (arguments: string list) : int =
    let project, names =
        match arguments |> List.tryFindIndex ((=) "--project") with
        | Some index when index + 1 < arguments.Length ->
            arguments[index + 1], List.take index arguments @ List.skip (index + 2) arguments
        | _ -> ".", arguments
    if names.IsEmpty || names |> List.exists _.StartsWith('-') then
        Say.asideLine "dotelm install PACKAGE... [--project DIR]"
        2
    else
        match install project names |> Host.run with
        | Ok() -> 0
        | Error problem ->
            Say.asideLine (problem.TrimEnd())
            1
