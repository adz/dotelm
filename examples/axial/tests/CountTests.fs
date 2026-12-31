/// The library runs on Axial's own pretend disk, which each test gives it as a service.
module Example.TextFile.Tests.CountTests

open System
open System.Threading
open Axial
open Axial.FileSystem
open DotElm
open DotElm.Core
open Xunit

let private services (files: IFileSystem) =
    let disk =
        { new IHasFileSystem with
            member _.FileSystem = files
        }
    Services.None.With<IHasFileSystem> disk

let private poem () = TestFileSystem [ "/poem.txt", "so much depends\nupon" ]

/// A disk on which reading a file does this.
let private reading work = TestFileSystem(readAllTextAsync = work)

let private words files path = task {
    let! counted = Work.Run(Count.words path, services files)
    return Display.Of counted
}

[<Fact>]
let ``a file that is there is read`` () = task {
    let! counted = words (poem ()) "/poem.txt"
    Assert.Equal("Ok 4", counted)
}

[<Fact>]
let ``a file that is missing is a case of its own`` () = task {
    let! counted = words (poem ()) "/prose.txt"
    Assert.Equal("Err \"There is no file /prose.txt.\"", counted)
}

[<Fact>]
let ``a file that may not be read is another`` () = task {
    let locked = reading (fun path -> Flow.fail (FileSystemError.Unauthorized(Some path, "Access is denied.")))
    let! counted = words locked "/poem.txt"
    Assert.Equal("Err \"/poem.txt may not be read.\"", counted)
}

[<Fact>]
let ``stopping the program stops the reading`` () = task {
    // axial-allow-raw-concurrency: (why: a host stops a program with a token)
    use stop = new CancellationTokenSource()
    let isStopped = ref false
    let endless =
        reading (fun _ ->
            Flow.sync stop.Cancel
            |> Flow.bind (fun () -> Flow.sleep (TimeSpan.FromDays 1.))
            |> Flow.map (fun () -> "")
            |> Flow.onExit (fun _ -> Flow.sync (fun () -> isStopped.Value <- true)))
    let running = Work.Run(Count.words "/poem.txt", services endless, stop.Token)
    let! _ = Assert.ThrowsAnyAsync<OperationCanceledException>(fun () -> running)
    Assert.True isStopped.Value
}
