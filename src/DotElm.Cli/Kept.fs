/// Kept recordings under tests/recordings: check them with the tests and approve changed outputs.
module DotElm.Cli.Kept

open System
open System.Reflection
open System.Security.Cryptography
open System.Text
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Cli.RecordingFile
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Programs

type private KeptFile = {
    Path: string
    Relative: string
    Logic: string
    Name: string
    Lines: string list
    Content: string
}

let private pathLeaf (path: string) =
    let mark = path.LastIndexOfAny [| '/'; '\\' |]
    if mark < 0 then path else path.Substring(mark + 1)

let private withoutExtension (name: string) =
    if name.EndsWith(".jsonl", StringComparison.Ordinal) then name.Substring(0, name.Length - 6) else name

let private keptFiles (project: string) : Flow<Host, string, KeptFile list> = flow {
    let root = project.TrimEnd('/', '\\') + "/tests/recordings"
    let! exists = FileSystem.directoryExists root |> Flow.mapError string
    if not exists then
        return []
    else
        let! folders =
            FileSystem.getDirectories root "*" System.IO.SearchOption.TopDirectoryOnly |> Flow.mapError string
        let! found =
            List.ofArray folders
            |> Flow.traverse (fun folder -> flow {
                let logic = pathLeaf folder
                let! files =
                    FileSystem.getFiles folder "*.jsonl" System.IO.SearchOption.TopDirectoryOnly
                    |> Flow.mapError string
                return!
                    List.ofArray files
                    |> Flow.traverse (fun file -> flow {
                        let! lines = FileSystem.readAllLines file |> Flow.mapError string
                        let linesList = List.ofArray lines
                        let name = pathLeaf file
                        let content =
                            SHA256.HashData(Encoding.UTF8.GetBytes(String.concat "\n" linesList))
                            |> Convert.ToHexString
                        return {
                            Path = file
                            Relative = $"tests/recordings/{logic}/{name}"
                            Logic = logic
                            Name = withoutExtension name
                            Lines = linesList
                            Content = content
                        }
                    })
            })
        return found |> List.concat |> List.sortBy (fun file -> file.Relative)
}

let private point = { Offset = 0; Line = 1; Column = 1 }
let private nowhere = { Start = point; End = point }

let private recordingFinding
    (path: string)
    (identifier: string)
    (logic: string)
    (code: string)
    (found: string)
    (hint: string)
    : Verification.Finding =
    {
        Kind = Verification.Kind.Unit
        Diagnostic = {
            Id = identifier
            Code = code
            Path = path
            Range = nowhere
            Expected = "the recording decides as the logic does now"
            Found = found
            Hint = hint
            Related = []
        }
        Basis = "replayed recording"
        Dependencies = [ logic ]
        Seed = None
        Arguments = None
        Shrink = None
        Diff = None
        ExceptionReason = None
    }

let private identifierOf (file: KeptFile) = $"{file.Logic}/{file.Name}"

let private approveHint (project: string) (file: KeptFile) =
    $"Run dotelm approve --project {project} --test {identifierOf file} if this is right."

let private keptFinding project file verdict =
    match verdict with
    | Ok(Replay.Same count) ->
        recordingFinding
            file.Relative
            (identifierOf file)
            file.Logic
            "V001"
            $"The logic decides the same in all {count} scans."
            ""
    | Ok(Replay.Differs text) ->
        recordingFinding file.Relative (identifierOf file) file.Logic "V002" (text + "\n" + approveHint project file) ""
    | Ok(Replay.HasCondition text)
    | Ok(Replay.HasFault text) ->
        recordingFinding file.Relative (identifierOf file) file.Logic "V002" text "Correct the logic."
    | Error message -> recordingFinding file.Relative (identifierOf file) file.Logic "V002" message ""

let private evaluateKeptFile project state runner file =
    match parseAndCheck file.Relative file.Lines with
    | Error message -> recordingFinding file.Relative (identifierOf file) file.Logic "V002" message ""
    | Ok recording -> keptFinding project file (Replay.evaluateState state runner file.Logic recording)

let private logicKey (graph: Core.Functions.Graph) (modules: Map<ModuleId, Core.Module>) (logicName: string) =
    match logicName.LastIndexOf '.' with
    | mark when mark > 0 && mark < logicName.Length - 1 ->
        let moduleName = logicName.Substring(0, mark)
        let functionName = logicName.Substring(mark + 1)
        let parts = moduleName.Split '.' |> List.ofArray
        match modules |> Map.tryFindKey (fun id _ -> id.Package = Project.package && id.Name = parts) with
        | Some id ->
            let name = { Module = id; Name = functionName }
            let code = if graph.Definitions.ContainsKey name then (graph.Fingerprint [ name ]).ToString("x32") else ""
            let owner = modules[id]
            let conditions =
                owner.Conditions
                |> List.filter (fun condition -> condition.Function.Name = functionName)
                |> List.map (fun condition ->
                    match condition.Kind with
                    | Requires -> "requires:" + condition.Text
                    | Ensures -> "ensures:" + condition.Text)
                |> String.concat "\n"
            let stateType =
                owner.Definitions
                |> List.collect snd
                |> List.tryFind (fun definition -> definition.Name.Name = functionName)
                |> Option.bind (fun definition -> Arrows.split definition.Body.Type |> fst |> List.tryItem 1)
            let invariants =
                match stateType with
                | None -> ""
                | Some target ->
                    modules
                    |> Map.toSeq
                    |> Seq.filter (fun (moduleId, _) -> moduleId.Package = Project.package)
                    |> Seq.collect (fun (_, module') -> module'.Invariants)
                    |> Seq.filter (fun invariant -> invariant.Target = target)
                    |> Seq.map (fun invariant -> invariant.Text)
                    |> String.concat "\n"
            $"{code}\n{conditions}\n{invariants}"
        | None -> ""
    | _ -> ""

/// Repeats recordings under `tests/recordings` and keeps answers by logic fingerprint, so watch does not repeat
/// them when nothing they call changed.
type Checker
    (project: string, catalog: Bootstrap.Catalog, assemblies: Reflection.Assembly list, surroundings: Surroundings) =
    let mutable cache: Map<string, string * string * Verification.Finding list> = Map.empty
    member _.Check
        (held: Held.Held)
        (reply: DotElm.Compiler.Checking.Session.Reply)
        (modules: unit -> Map<ModuleId, Core.Module>)
        : Verification.Finding list =
        match Host.run (keptFiles project) with
        | Error message -> [
            recordingFinding "tests/recordings" "recordings" "" "V002" $"The recordings could not be read: {message}" ""
          ]
        | Ok files when files.IsEmpty -> []
        | Ok files ->
            let modules = modules ()
            let definitions =
                modules
                |> Map.toSeq
                |> Seq.collect (fun (_, owner) -> Core.Definitions.ofModule owner)
                |> Seq.map (fun definition -> definition.Name, definition)
                |> Map.ofSeq
            let graph = Core.Functions.Graph definitions
            let pending =
                files
                |> List.filter (fun file ->
                    let key = logicKey graph modules file.Logic
                    match Map.tryFind file.Relative cache with
                    | Some(cachedKey, content, _) when cachedKey = key && content = file.Content -> false
                    | _ -> true)
            if not pending.IsEmpty then
                use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L, surroundings)
                let state = Replay.stateFor project catalog assemblies held reply surroundings
                for file in pending do
                    let key = logicKey graph modules file.Logic
                    let findings = [ evaluateKeptFile project state runner file ]
                    cache <- cache.Add(file.Relative, (key, file.Content, findings))
            files
            |> List.choose (fun file ->
                Map.tryFind file.Relative cache |> Option.map (fun (_, _, findings) -> findings))
            |> List.concat

let private approveDifference project state runner file recording =
    match Replay.newOutputs state runner file.Logic recording with
    | Error message -> Error(recordingFinding file.Relative (identifierOf file) file.Logic "V002" message "")
    | Ok outputs ->
        let updated = {
            recording with
                Scans = List.map2 (fun scan output -> { scan with Outputs = Some output }) recording.Scans outputs
        }
        match Replay.evaluateState state runner file.Logic updated with
        | Ok(Replay.Same _) ->
            let text = encode file.Lines.Head updated
            match Host.run (write file.Path text) with
            | Ok() -> Ok(Some file.Relative)
            | Error problem -> Error(recordingFinding file.Relative (identifierOf file) file.Logic "V002" problem "")
        | Ok(Replay.Differs message)
        | Ok(Replay.HasCondition message)
        | Ok(Replay.HasFault message) ->
            Error(recordingFinding file.Relative (identifierOf file) file.Logic "V002" message "")
        | Error message -> Error(recordingFinding file.Relative (identifierOf file) file.Logic "V002" message "")

let private approveFile project state runner file =
    match parseAndCheck file.Relative file.Lines with
    | Error message -> Error(recordingFinding file.Relative (identifierOf file) file.Logic "V002" message "")
    | Ok recording ->
        match Replay.evaluateState state runner file.Logic recording with
        | Ok(Replay.Same _) -> Ok None
        | Ok(Replay.Differs _) -> approveDifference project state runner file recording
        | Ok(Replay.HasCondition message)
        | Ok(Replay.HasFault message) ->
            Error(recordingFinding file.Relative (identifierOf file) file.Logic "V002" message "Correct the logic.")
        | Error message -> Error(recordingFinding file.Relative (identifierOf file) file.Logic "V002" message "")

let private selectedRecording selection file =
    match selection with
    | None -> true
    | Some selected ->
        selected = identifierOf file || selected = file.Relative || selected = file.Relative.Replace(".jsonl", "")

/// Whether `dotelm approve --test NAME` names a kept recording rather than an Elm test.
let matchesKept (project: string) (selection: string) : bool =
    match Host.run (keptFiles project) with
    | Ok files -> files |> List.exists (selectedRecording (Some selection))
    | Error _ -> false

/// Writes new outputs for kept recordings whose decisions changed, only when the whole recording then passes.
let approve
    (project: string)
    (catalog: Bootstrap.Catalog)
    (assemblies: Reflection.Assembly list)
    (surroundings: Surroundings)
    (selection: string option)
    : Result<string list * Verification.Finding list, string> =
    match Host.run (keptFiles project) with
    | Error message -> Error message
    | Ok files ->
        let chosen = files |> List.filter (selectedRecording selection)
        if chosen.IsEmpty then
            Ok([], [])
        else
            match Replay.stateFromProject project catalog assemblies surroundings with
            | Error message -> Error message
            | Ok state ->
                use runner = new Evaluate.Runner(5, 256L * 1024L * 1024L, surroundings)
                let written = ResizeArray<string>()
                let failures = ResizeArray<Verification.Finding>()
                for file in chosen do
                    match approveFile project state runner file with
                    | Ok(Some relative) -> written.Add relative
                    | Ok None -> ()
                    | Error finding -> failures.Add finding
                Ok(List.ofSeq written, List.ofSeq failures)
