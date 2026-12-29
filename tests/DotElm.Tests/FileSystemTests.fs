/// The `FileSystem` library: what is written stays written, and nothing is read half.
module DotElm.Tests.FileSystemTests

open System
open System.IO
open System.Threading
open DotElm
open DotElm.Files
open Xunit

let private inFolder (work: string -> unit) =
    let folder = Directory.CreateTempSubdirectory "dotelm-files-"
    try
        work folder.FullName
    finally
        folder.Delete true

let private runOn services (work: Core.Task<string, 'A>) =
    Core.Work.Run(work, services, CancellationToken.None).GetAwaiter().GetResult()

let private run work = runOn (FileSystem.Services Services.None) work

let private succeeded (result: Core.Result<string, 'A>) =
    match result with
    | :? Core.Result<string, 'A>.Ok as ok -> ok.Item0
    | other -> failwith $"{other}"

let private value work = run work |> succeeded

let private problem work =
    match run work with
    | :? Core.Result<string, 'A>.Err as error -> error.Item0
    | other -> failwith $"{other}"

let private texts (work: Core.Task<string, ElmList<string>>) = (value work).ToArray() |> List.ofArray
let private lines path = texts (FileSystem.ReadLines path)

[<Fact>]
let ``lines come back in order, and the folder is made`` () =
    inFolder (fun folder ->
        let path = Path.Combine(folder, "new", "orders")
        Assert.Empty(lines path)
        for line in [ "one"; ""; "drei ü 😀" ] do
            value (FileSystem.AppendLine(path, line)) |> ignore
        Assert.Equal<string list>([ "one"; ""; "drei ü 😀" ], lines path)
        Assert.Equal("one\n\ndrei ü 😀\n", File.ReadAllText path))

/// The program was stopped while it wrote, at any byte of the line.
[<Fact>]
let ``a line that was never finished is not read, and the next one takes its place`` () =
    let whole = Text.Encoding.UTF8.GetBytes "one\nzwei ü\n"
    inFolder (fun folder ->
        let path = Path.Combine(folder, "orders")
        for length in 0 .. whole.Length do
            File.WriteAllBytes(path, whole[.. length - 1])
            let kept =
                if length = whole.Length then [ "one"; "zwei ü" ]
                elif length >= 4 then [ "one" ]
                else []
            Assert.Equal<string list>(kept, lines path)
            value (FileSystem.AppendLine(path, "next")) |> ignore
            Assert.Equal<string list>(kept @ [ "next" ], lines path))

[<Fact>]
let ``an unfinished line may be longer than what is read at once`` () =
    inFolder (fun folder ->
        let path = Path.Combine(folder, "orders")
        File.WriteAllText(path, "one\n" + String('x', 100_000))
        value (FileSystem.AppendLine(path, "two")) |> ignore
        Assert.Equal("one\ntwo\n", File.ReadAllText path))

[<Fact>]
let ``a line with a line break is refused, and nothing is written`` () =
    inFolder (fun folder ->
        let path = Path.Combine(folder, "orders")
        Assert.Contains("line break", problem (FileSystem.AppendLine(path, "a\nb")))
        Assert.False(File.Exists path))

[<Fact>]
let ``several at once are all kept whole`` () =
    inFolder (fun folder ->
        let path = Path.Combine(folder, "orders")
        let services = FileSystem.Services Services.None
        let write number =
            Core.Work.Run(FileSystem.AppendLine(path, $"line {number}"), services, CancellationToken.None)
        let all = [| for number in 1..40 -> write number |]
        for result in Tasks.Task.WhenAll(all).GetAwaiter().GetResult() do
            succeeded result |> ignore
        Assert.Equal<string list>(List.sort [ for number in 1..40 -> $"line {number}" ], List.sort (lines path)))

[<Fact>]
let ``a text is replaced as a whole, and leaves nothing beside it`` () =
    inFolder (fun folder ->
        let path = Path.Combine(folder, "new", "prices")
        Assert.IsType<Core.Maybe<string>.Nothing>(value (FileSystem.Read path)) |> ignore
        value (FileSystem.Write(path, "a longer text\r\n")) |> ignore
        value (FileSystem.Write(path, "ü")) |> ignore
        Assert.Equal("ü", (value (FileSystem.Read path) :?> Core.Maybe<string>.Just).Item0)
        Assert.Single(Directory.GetFileSystemEntries(Path.Combine(folder, "new"))) |> ignore)

[<Fact>]
let ``names are in order, and a missing folder or file is no failure`` () =
    inFolder (fun folder ->
        for name in [ "b"; "a"; ".hidden"; "B" ] do
            File.WriteAllText(Path.Combine(folder, name), "")
        Directory.CreateDirectory(Path.Combine(folder, "inner")) |> ignore
        Assert.Equal<string list>([ "B"; "a"; "b" ], texts (FileSystem.Names folder))
        value (FileSystem.Delete(Path.Combine(folder, "a"))) |> ignore
        value (FileSystem.Delete(Path.Combine(folder, "a"))) |> ignore
        Assert.Equal<string list>([ "B"; "b" ], texts (FileSystem.Names folder))
        Assert.Empty(texts (FileSystem.Names(Path.Combine(folder, "missing")))))

[<Fact>]
let ``a failure names the file, and a file that is no text is one`` () =
    inFolder (fun folder ->
        Assert.Contains(folder, problem (FileSystem.Read folder))
        Assert.Contains(folder, problem (FileSystem.AppendLine(folder, "x")))
        let path = Path.Combine(folder, "picture")
        File.WriteAllBytes(path, [| 0xFFuy; 0xFEuy; 0xFFuy; 10uy |])
        Assert.Contains("picture", problem (FileSystem.Read path))
        Assert.Contains("UTF-8", problem (FileSystem.ReadLines path)))

[<Fact>]
let ``find above recognizes files and folders and stops at the nearest one`` () =
    let disk = SimulatedDisk 0L
    let services = FileSystem.Services(Services.None, disk)
    let find folder marker = runOn services (FileSystem.FindAbove(folder, marker)) |> succeeded
    let root = Path.GetFullPath "project"
    let worktree = Path.Combine(root, "worktree")
    let inside = Path.Combine(worktree, "source", "nested")
    disk.FileSystem.CreateDirectory(Path.Combine(root, ".marker"))
    disk.FileSystem.CreateDirectory inside
    disk.FileSystem
        .OpenFile(Path.Combine(worktree, ".marker"), FileMode.Create, FileAccess.Write, FileShare.None)
        .Dispose()
    Assert.Equal(worktree, (find inside ".marker" :?> Core.Maybe<string>.Just).Item0)
    Assert.Equal(root, (find root ".marker" :?> Core.Maybe<string>.Just).Item0)
    Assert.IsType<Core.Maybe<string>.Nothing>(find inside ".missing") |> ignore

let private exerciseLock services path =
    let run work = runOn services work
    let body = Core.Flows.Succeed "ran"
    let lock work = FileSystem.Exclusively(path, 0L, work)
    let failure = Core.Flows.Fail<string, string> "body failed"
    Assert.Equal("body failed", (run (lock failure) :?> Core.Result<string, string>.Err).Item0)
    let busy = (run (lock (lock body)) :?> Core.Result<string, string>.Err).Item0
    Assert.Contains(path, busy)
    Assert.Contains("timed out", busy)
    Assert.Equal("ran", run (lock body) |> succeeded)

[<Fact>]
let ``an exclusive file lock excludes another opener and releases after a failed task`` () =
    inFolder (fun folder ->
        let path = Path.Combine(folder, "new", "owner.lock")
        exerciseLock (FileSystem.Services Services.None) path
        Assert.True(File.Exists path))

[<Fact>]
let ``the simulated disk also excludes other openers of the same lock`` () =
    exerciseLock (FileSystem.Services(Services.None, SimulatedDisk 0L)) (Path.GetFullPath "owner.lock")
