/// Approved files of what tests made. Running tests only reads them; `approve` is the only thing that writes them.
module DotElm.Cli.Snapshots

open System
open System.IO
open System.Text

[<Literal>]
let private Folder = "tests/snapshots"

type Snapshot = {
    /// From the project, with `/`.
    Path: string
    Content: string
    Approved: string option
}

/// Encoded already, except that a segment of only dots would leave the folder.
let private segment (value: string) = if value |> Seq.forall ((=) '.') then value.Replace(".", "%2E") else value

let private bytes (value: string) = Encoding.UTF8.GetBytes value

/// What a test recorded, with the approved file as it is now. Only the test's name is encoded already.
let read (project: string) (test: string) (name: string) content =
    let segments = Array.append (test.Split '/') [| Uri.EscapeDataString name |] |> Array.map segment
    let path = Folder + "/" + String.Join("/", segments) + ".txt"
    let file = Path.Combine(project, path)
    { Path = path; Content = content; Approved = if File.Exists file then Some(File.ReadAllText file) else None }

let matches snapshot = snapshot.Approved |> Option.exists (fun approved -> bytes approved = bytes snapshot.Content)

/// Writes what the test made as the approved file.
let approve (project: string) snapshot =
    let file = Path.Combine(project, snapshot.Path)
    Directory.CreateDirectory(Path.GetDirectoryName file) |> ignore
    // Through another file, so that stopping halfway leaves the old one.
    let next = file + ".new"
    File.WriteAllBytes(next, bytes snapshot.Content)
    File.Move(next, file, true)

/// Approved files that are not among these.
let unused (project: string) (used: Set<string>) =
    let folder = Path.Combine(project, Folder)
    if Directory.Exists folder then
        Directory.GetFiles(folder, "*.txt", SearchOption.AllDirectories)
        |> Array.map (fun path -> Path.GetRelativePath(project, path).Replace('\\', '/'))
        |> Array.filter (used.Contains >> not)
        |> Array.sortWith (fun a b -> String.CompareOrdinal(a, b))
        |> List.ofArray
    else
        []

[<Literal>]
let private MostLines = 40

let private visible (line: string) = line.Replace("\r", "\\r").Replace("\t", "\\t")

/// The lines between what is the same at the start and the end, with two of those on each side.
let private changes (before: string) (after: string) =
    let before, after = before.Split '\n', after.Split '\n'
    let shorter = min before.Length after.Length
    let mutable first = 0
    while first < shorter && before[first] = after[first] do
        first <- first + 1
    let mutable last = 0
    while last < shorter - first && before[before.Length - 1 - last] = after[after.Length - 1 - last] do
        last <- last + 1
    let marked mark (lines: string array) = lines |> Array.map (fun line -> mark + visible line)
    let part (lines: string array) = lines[first .. lines.Length - 1 - last]
    Array.concat [
        marked " " before[max 0 (first - 2) .. first - 1]
        marked "-" (part before)
        marked "+" (part after)
        marked " " (before[before.Length - last ..] |> Array.truncate 2)
    ]

let diff snapshot =
    let lines =
        match snapshot.Approved with
        | Some approved -> changes approved snapshot.Content
        | None -> snapshot.Content.Split '\n' |> Array.map (fun line -> "+" + visible line)
    if lines.Length > MostLines then
        Array.append (Array.truncate MostLines lines) [| $"({lines.Length - MostLines} more lines)" |]
    else
        lines
    |> String.concat "\n"
