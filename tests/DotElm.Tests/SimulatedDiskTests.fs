/// The simulated disk gives what a real one gives, and the `FileSystem` library keeps its word when the power goes off.
module DotElm.Tests.SimulatedDiskTests

open System
open System.Collections.Generic
open System.IO
open System.Threading
open Axial
open Axial.FileSystem
open DotElm
open DotElm.Files
open DotElm.Tests.Libraries
open Xunit

let private runWith (services: Services) (work: Core.Task<ElmTuple<string, string>, 'A>) =
    match Core.Work.Run(work, services, CancellationToken.None).GetAwaiter().GetResult() with
    | :? Core.Result<ElmTuple<string, string>, 'A>.Ok as ok -> Ok ok.Item0
    | :? Core.Result<ElmTuple<string, string>, 'A>.Err as error -> Error(error.Item0.Item0, error.Item0.Item1)
    | _ -> failwith "no result"

let private on (seed: int64) (disk: SimulatedDisk) =
    FileSystem.Services(Services.None.With<Core.IClock>(Core.SimulatedClock()).With<Core.Seed>(Core.Seed seed), disk)

let private shown (texts: Result<ElmList<string>, string * string>) =
    match texts with
    | Ok lines -> String.concat "|" (lines.ToArray())
    | Error(kind, _) -> "failure: " + kind

let private text (found: Result<string, string * string>) =
    match found with
    | Ok text -> "text " + text
    | Error("FileNotFound", _) -> "none"
    | Error(kind, _) -> "failure: " + kind

/// What was found, or what kind of failure it was.
let private kind (found: Result<'A, string * string>) =
    match found with
    | Ok found -> $"found {found}"
    | Error(kind, _) -> "failure: " + kind

/// Libraries can call the functions of Axial themselves.
[<Fact>]
let ``Axial reads and writes texts on a simulated disk as on a real one`` () =
    let folder = Directory.CreateTempSubdirectory "dotelm-axial-"
    try
        let simulated = (SimulatedDisk 1L).FileSystem
        simulated.CreateDirectory folder.FullName
        let told (files: IFileSystem) =
            let disk =
                { new IHasFileSystem with
                    member _.FileSystem = files
                }
            let run work = string (Flow.run disk work)
            let path name = Path.Combine(folder.FullName, name)
            let bytes = Array.append (Text.Encoding.UTF8.GetPreamble()) (Text.Encoding.UTF8.GetBytes "é\r\nb")
            [
                run (FileSystem.readAllText (path "a"))
                run (FileSystem.readAllTextAsync (path "a"))
                run (FileSystem.readAllTextAsync (path "in/a"))
                run (FileSystem.writeAllText (path "a") "one\ntwo\n")
                run (FileSystem.readAllText (path "a"))
                run (FileSystem.readAllLines (path "a") |> Flow.map (String.concat "|"))
                run (FileSystem.writeAllTextAsync (path "a") "é")
                run (FileSystem.readAllTextAsync (path "a"))
                run (FileSystem.readAllBytesAsync (path "a") |> Flow.map Convert.ToHexString)
                run (FileSystem.writeAllBytes (path "b") bytes)
                run (FileSystem.readAllTextAsync (path "b"))
                run (FileSystem.readAllLinesAsync (path "b") |> Flow.map (String.concat "|"))
                // Each system has its own words for a folder that is no file, but it is the same case.
                match Flow.run disk (FileSystem.readAllTextAsync folder.FullName) with
                | Exit.Failure(Cause.Fail(FileSystemError.Unauthorized(Some path, _))) -> $"unauthorized {path}"
                | other -> string other
            ]
        Assert.Equal<string list>(told FileSystem.live, told simulated)
    finally
        folder.Delete true

/// Any work with files, on both disks.
[<Fact>]
let ``a simulated disk answers as a real one`` () =
    let compare seed =
        let folder = Directory.CreateTempSubdirectory "dotelm-both-"
        try
            let chance = Random seed
            let disk = SimulatedDisk(int64 seed)
            disk.FileSystem.CreateDirectory folder.FullName
            let real = FileSystem.Services Services.None
            let simulated = on (int64 seed) disk
            let paths = [ for name in [ "a"; "b"; "in/c"; "in/d" ] -> Path.Combine(folder.FullName, name) ]
            for step in 1..40 do
                let path = paths[chance.Next paths.Length]
                let both (work: unit -> Core.Task<ElmTuple<string, string>, 'A>) show =
                    let expected, found = show (runWith real (work ())), show (runWith simulated (work ()))
                    if expected <> found then failwith $"seed {seed}, step {step}: '{expected}' and '{found}'"
                match chance.Next 12 with
                | 0 -> both (fun () -> FileSystem.AppendLine(path, $"line {step}")) string
                | 1 -> both (fun () -> FileSystem.WriteAllTextAtomic(path, $"text {step}\nand more")) string
                | 2 -> both (fun () -> FileSystem.DeleteFile path) string
                | 3 -> both (fun () -> FileSystem.ReadLines path) shown
                | 4 -> both (fun () -> FileSystem.Names(Path.GetDirectoryName path)) shown
                | 5 -> both (fun () -> FileSystem.ReadAllText path) text
                | 6 -> both (fun () -> FileSystem.GetFileLength path) kind
                | 7 -> both (fun () -> FileSystem.GetFileLastWriteTimeUtc path) (Result.map ignore >> kind)
                | 8 -> both (fun () -> FileSystem.CreateDirectory path) kind
                | 9 ->
                    both
                        (fun () -> FileSystem.WriteAllBytes(path, Core.Bytes(ReadOnlyMemory [| 7uy; byte step |])))
                        kind
                | 10 -> both (fun () -> FileSystem.ReadAllBytes path) kind
                | _ ->
                    let other = paths[chance.Next paths.Length]
                    let isOverwriting = chance.Next 2 = 0
                    if other <> path then both (fun () -> FileSystem.MoveFile(path, other, isOverwriting)) kind
        finally
            folder.Delete true
    [ 1..60 ] |> sideBySide compare |> ignore

/// Adds lines until the power goes off at a change of the disk, and gives the ones that were confirmed.
let private adding (disk: SimulatedDisk) seed step =
    disk.Power.CutAt <- step
    let confirmed = List<string>()
    for line in [ "one"; "two"; "drei \u00fc"; "four" ] do
        match runWith (on seed disk) (FileSystem.AppendLine("orders", line)) with
        | Ok _ -> confirmed.Add line
        | Error _ -> Assert.True disk.Power.IsOff
    List.ofSeq confirmed

[<Fact>]
let ``a line that was confirmed is there after the power went off, at whatever moment`` () =
    let whole = SimulatedDisk 1L
    let all = adding whole 1L Int32.MaxValue
    Assert.Equal(4, all.Length)
    /// Whether there was one line more than was confirmed.
    let isUnfinished (step, seed: int64) =
        let disk = SimulatedDisk seed
        let confirmed = adding disk seed step
        disk.Power.Restart()
        let saved =
            match runWith (on seed disk) (FileSystem.ReadLines "orders") with
            | Ok lines -> List.ofArray (lines.ToArray())
            | Error(_, reason) -> failwith reason
        // At most the one line more that was being written.
        if saved <> confirmed && saved <> List.take (confirmed.Length + 1) all then
            failwith $"seed {seed}, change {step}: confirmed {confirmed}, saved {saved}"
        Assert.Equal(Ok(DotElm.Unit()), runWith (on seed disk) (FileSystem.AppendLine("orders", "next")))
        Assert.Equal(
            String.concat "|" (saved @ [ "next" ]),
            shown (runWith (on seed disk) (FileSystem.ReadLines "orders"))
        )
        saved <> confirmed
    let cuts = List.allPairs [ 0 .. whole.Power.Steps - 1 ] [ 1L .. 40L ]
    Assert.True(
        cuts |> sideBySide isUnfinished |> List.contains true,
        "The power never went off with a line half confirmed."
    )

[<Fact>]
let ``a text is the old one or the new one after the power went off, at whatever moment`` () =
    let write (disk: SimulatedDisk) seed text = runWith (on seed disk) (FileSystem.WriteAllTextAtomic("settings", text))
    let left (step, seed: int64) =
        let disk = SimulatedDisk seed
        Assert.Equal(Ok(DotElm.Unit()), write disk seed "old")
        // What came before is safe: this is about the second text alone.
        disk.Power.Restart()
        let before = text (runWith (on seed disk) (FileSystem.ReadAllText "settings"))
        disk.Power.CutAt <- disk.Power.Steps + step
        write disk seed "new and longer" |> ignore
        disk.Power.Restart()
        let after = text (runWith (on seed disk) (FileSystem.ReadAllText "settings"))
        if after <> before && after <> "text new and longer" then
            failwith $"seed {seed}, change {step}: '{before}' became '{after}'"
        after
    let found = List.allPairs [ 0..8 ] [ 1L .. 40L ] |> sideBySide left
    Assert.Contains("text old", found)
    Assert.Contains("text new and longer", found)

[<Fact>]
let ``a text that was confirmed is there after the power went off`` () =
    let lost = [
        for seed in 1L .. 40L do
            let disk = SimulatedDisk seed
            let write text = runWith (on seed disk) (FileSystem.WriteAllTextAtomic("settings", text))
            Assert.Equal(Ok(DotElm.Unit()), write "old")
            Assert.Equal(Ok(DotElm.Unit()), write "new")
            disk.Power.Restart()
            match text (runWith (on seed disk) (FileSystem.ReadAllText "settings")) with
            | "text new" -> ()
            | other -> $"seed {seed}: {other}"
    ]
    Assert.Empty lost

[<Fact>]
let ``a file that was deleted stays away after the power went off`` () =
    for seed in 1L .. 40L do
        let disk = SimulatedDisk seed
        Assert.Equal(Ok(DotElm.Unit()), runWith (on seed disk) (FileSystem.AppendLine("orders", "one")))
        Assert.Equal(Ok(DotElm.Unit()), runWith (on seed disk) (FileSystem.DeleteFile "orders"))
        disk.Power.Restart()
        Assert.Equal("none", text (runWith (on seed disk) (FileSystem.ReadAllText "orders")))

/// The last step of what is refused may be the one that fails, and then it is there all the same, but whole.
[<Fact>]
let ``on a disk that fails now and then, every confirmed line is there, and no half ones`` () =
    let refusals (seed: int64) =
        let mutable refused = 0
        let disk = SimulatedDisk seed
        let lines = List<string * bool>()
        for number in 1..12 do
            disk.Failing <- 25
            let line = $"line {number}"
            let isConfirmed =
                runWith (on seed disk) (FileSystem.AppendLine("orders", line)) |> Microsoft.FSharp.Core.Result.isOk
            lines.Add(line, isConfirmed)
            if not isConfirmed then refused <- refused + 1
            disk.Failing <- 0
            if number = 6 then disk.Power.Restart()
            let saved = shown (runWith (on seed disk) (FileSystem.ReadLines "orders"))
            let found = saved.Split('|', StringSplitOptions.RemoveEmptyEntries)
            let expected = [
                for line, isConfirmed in lines do
                    if isConfirmed || Array.contains line found then line
            ]
            if List.ofArray found <> expected then failwith $"seed {seed}: of {List.ofSeq lines} there is {saved}"
        refused
    let refused = [ 1L .. 300L ] |> sideBySide refusals |> List.sum
    Assert.InRange(refused, 500, 3000)

[<Fact>]
let ``on a disk that fails now and then, a text is the last one confirmed or one refused after it`` () =
    let refusals (seed: int64) =
        let mutable refused = 0
        let disk = SimulatedDisk seed
        let mutable possible = [ "none" ]
        for number in 1..12 do
            disk.Failing <- 15
            let next = $"text number {number}"
            match runWith (on seed disk) (FileSystem.WriteAllTextAtomic("settings", next)) with
            | Ok _ -> possible <- [ "text " + next ]
            | Error _ ->
                refused <- refused + 1
                possible <- "text " + next :: possible
            disk.Failing <- 0
            let saved = text (runWith (on seed disk) (FileSystem.ReadAllText "settings"))
            if not (List.contains saved possible) then failwith $"seed {seed}: '{saved}' is none of {possible}"
        refused
    let refused = [ 1L .. 300L ] |> sideBySide refusals |> List.sum
    Assert.InRange(refused, 300, 3000)
