/// The simulated disk gives what a real one gives, and the `FileSystem` library keeps its word when the power goes off.
module DotElm.Tests.SimulatedDiskTests

open System
open System.Collections.Generic
open System.IO
open System.Threading
open DotElm
open DotElm.Files
open Xunit

let private runWith (services: Services) (work: Core.Task<string, 'A>) =
    match Core.Work.Run(work, services, CancellationToken.None).GetAwaiter().GetResult() with
    | :? Core.Result<string, 'A>.Ok as ok -> Ok ok.Item0
    | :? Core.Result<string, 'A>.Err as error -> Error error.Item0
    | _ -> failwith "no result"

let private on (seed: int64) (disk: SimulatedDisk) =
    FileSystem.Services(Services.None.With<Core.IClock>(Core.SimulatedClock()).With<Core.Seed>(Core.Seed seed), disk)

let private shown (texts: Result<ElmList<string>, string>) =
    match texts with
    | Ok lines -> String.concat "|" (lines.ToArray())
    | Error problem -> "failure: " + (problem.Split ": ")[0]

let private text (found: Result<Core.Maybe<string>, string>) =
    match found with
    | Ok(:? Core.Maybe<string>.Just as just) -> "text " + just.Item0
    | Ok _ -> "none"
    | Error problem -> "failure: " + (problem.Split ": ")[0]

/// Any work with files, on both disks.
[<Fact>]
let ``a simulated disk answers as a real one`` () =
    for seed in 1..60 do
        let folder = Directory.CreateTempSubdirectory "dotelm-both-"
        try
            let chance = Random seed
            let disk = SimulatedDisk(int64 seed)
            let real = FileSystem.Services Services.None
            let simulated = on (int64 seed) disk
            let paths = [ for name in [ "a"; "b"; "in/c"; "in/d" ] -> Path.Combine(folder.FullName, name) ]
            for step in 1..40 do
                let path = paths[chance.Next paths.Length]
                let both (work: unit -> Core.Task<string, 'A>) show =
                    let expected, found = show (runWith real (work ())), show (runWith simulated (work ()))
                    if expected <> found then failwith $"seed {seed}, step {step}: '{expected}' and '{found}'"
                match chance.Next 6 with
                | 0 -> both (fun () -> FileSystem.AppendLine(path, $"line {step}")) string
                | 1 -> both (fun () -> FileSystem.Write(path, $"text {step}\nand more")) string
                | 2 -> both (fun () -> FileSystem.Delete path) string
                | 3 -> both (fun () -> FileSystem.ReadLines path) shown
                | 4 -> both (fun () -> FileSystem.Names(Path.GetDirectoryName path)) shown
                | _ -> both (fun () -> FileSystem.Read path) text
        finally
            folder.Delete true

/// Adds lines until the power goes off at a change of the disk, and gives the ones that were confirmed.
let private adding (disk: SimulatedDisk) seed step =
    disk.CutAt <- step
    let confirmed = List<string>()
    for line in [ "one"; "two"; "drei \u00fc"; "four" ] do
        match runWith (on seed disk) (FileSystem.AppendLine("orders", line)) with
        | Ok _ -> confirmed.Add line
        | Error _ -> Assert.True disk.IsOff
    List.ofSeq confirmed

[<Fact>]
let ``a line that was confirmed is there after the power went off, at whatever moment`` () =
    let whole = SimulatedDisk 1L
    let all = adding whole 1L Int32.MaxValue
    Assert.Equal(4, all.Length)
    let mutable unfinished = 0
    for step in 0 .. whole.Steps - 1 do
        for seed in 1L .. 40L do
            let disk = SimulatedDisk seed
            let confirmed = adding disk seed step
            disk.Restart()
            let saved =
                match runWith (on seed disk) (FileSystem.ReadLines "orders") with
                | Ok lines -> List.ofArray (lines.ToArray())
                | Error problem -> failwith problem
            // At most the one line more that was being written.
            if saved <> confirmed && saved <> List.take (confirmed.Length + 1) all then
                failwith $"seed {seed}, change {step}: confirmed {confirmed}, saved {saved}"
            if saved <> confirmed then unfinished <- unfinished + 1
            Assert.Equal(Ok(DotElm.Unit()), runWith (on seed disk) (FileSystem.AppendLine("orders", "next")))
            Assert.Equal(
                String.concat "|" (saved @ [ "next" ]),
                shown (runWith (on seed disk) (FileSystem.ReadLines "orders"))
            )
    Assert.True(unfinished > 0, "The power never went off with a line half confirmed.")

[<Fact>]
let ``a text is the old one or the new one after the power went off, at whatever moment`` () =
    let write (disk: SimulatedDisk) seed text = runWith (on seed disk) (FileSystem.Write("settings", text))
    let found = HashSet<string>()
    for step in 0..8 do
        for seed in 1L .. 40L do
            let disk = SimulatedDisk seed
            Assert.Equal(Ok(DotElm.Unit()), write disk seed "old")
            // What came before is safe: this is about the second text alone.
            disk.Restart()
            let before = text (runWith (on seed disk) (FileSystem.Read "settings"))
            disk.CutAt <- disk.Steps + step
            write disk seed "new and longer" |> ignore
            disk.Restart()
            let after = text (runWith (on seed disk) (FileSystem.Read "settings"))
            if after <> before && after <> "text new and longer" then
                failwith $"seed {seed}, change {step}: '{before}' became '{after}'"
            found.Add after |> ignore
    Assert.Contains("text old", found)
    Assert.Contains("text new and longer", found)

[<Fact>]
let ``a text that was confirmed is there after the power went off`` () =
    let lost = [
        for seed in 1L .. 40L do
            let disk = SimulatedDisk seed
            let write text = runWith (on seed disk) (FileSystem.Write("settings", text))
            Assert.Equal(Ok(DotElm.Unit()), write "old")
            Assert.Equal(Ok(DotElm.Unit()), write "new")
            disk.Restart()
            match text (runWith (on seed disk) (FileSystem.Read "settings")) with
            | "text new" -> ()
            | other -> $"seed {seed}: {other}"
    ]
    Assert.Empty lost

[<Fact>]
let ``a file that was deleted stays away after the power went off`` () =
    for seed in 1L .. 40L do
        let disk = SimulatedDisk seed
        Assert.Equal(Ok(DotElm.Unit()), runWith (on seed disk) (FileSystem.AppendLine("orders", "one")))
        Assert.Equal(Ok(DotElm.Unit()), runWith (on seed disk) (FileSystem.Delete "orders"))
        disk.Restart()
        Assert.Equal("none", text (runWith (on seed disk) (FileSystem.Read "orders")))
