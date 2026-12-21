module DotElm.Tests.ConversationTests

open System
open System.Diagnostics
open System.IO
open DotElm.Programs
open Xunit

let private settings script = {
    Program = "/bin/sh"
    Arguments = [ "-c"; script ]
    Environment = [ "PATH", "/usr/bin:/bin"; "GIVEN", "yes" ]
    MemoryBytes = None
    ReplyCharacters = 1000
    ErrorBytes = 1000L
}
let private talk script action =
    use conversation = new Conversation(settings script)
    action conversation
let private echo = "while read -r line; do echo \"<$line>\"; done"

[<Fact>]
let ``each line is answered with a line, and the program stays`` () =
    talk ("echo ready; " + echo) (fun it ->
        Assert.Equal(Ok "ready", it.Hear 5000)
        for number in 1..500 do
            Assert.Equal(Ok $"<{number}>", it.Ask(string number, 5000)))

[<Fact>]
let ``only the environment it is given reaches it`` () =
    talk "read -r line; echo $GIVEN $HOME $USER $(env | wc -l)" (fun it ->
        match it.Ask("", 5000) with
        | Ok text -> Assert.Matches("^yes [2-6]$", text) // The shell adds a few of its own.
        | other -> failwith $"%A{other}")

[<Fact>]
let ``it says why a conversation ended, and keeps saying it`` () =
    let ends script =
        talk script (fun it ->
            let reason = it.Ask("?", 1500)
            Assert.Equal(reason, it.Ask("?", 1500))
            match reason with
            | Error reason -> reason
            | Ok text -> failwith text)
    Assert.Equal(Ended.NoReplyInTime, ends "sleep 60")
    Assert.Equal(Ended.TooMuchOutput, ends "read -r line; head -c 5000 /dev/zero | tr '\\0' x; sleep 60")
    Assert.Equal(Ended.TooMuchOutput, ends "read -r line; head -c 5000 /dev/zero >&2; sleep 60")
    match ends "read -r line; exit 3" with
    | Ended.Stopped _ -> ()
    | other -> failwith $"%A{other}"
    use missing = new Conversation({ settings "" with Program = "/no/such/program" })
    match missing.Ask("?", 5000) with
    | Error(Ended.NotStarted _) -> ()
    | other -> failwith $"%A{other}"

[<Fact>]
let ``it is stopped for using too much memory`` () =
    let greedy = {
        settings "read -r line; head -c 200000000 /dev/zero | tail -c 200000000 | wc -c" with
            MemoryBytes = Some 1000L
    }
    use it = new Conversation(greedy)
    Assert.Equal(Error Ended.TooMuchMemory, it.Ask("?", 20000))

/// .NET takes process 0 to mean the one that asks, and a program that has not started yet has no other number.
[<Fact>]
let ``a program that has not started uses no memory`` () =
    Assert.Equal(0L, Conversation.MemoryOf 0)
    Assert.InRange(Conversation.MemoryOf Environment.ProcessId, 1L, Int64.MaxValue)

[<Fact>]
let ``what it started ends with it`` () =
    let path = Path.GetTempFileName()
    let watch = Stopwatch.StartNew()
    talk $"sleep 60 & echo $! > {path}; echo ready; wait" (fun it -> Assert.Equal(Ok "ready", it.Hear 5000))
    Assert.InRange(watch.ElapsedMilliseconds, 0L, 10000L)
    let identifier = Int32.Parse(File.ReadAllText path)
    File.Delete path
    let gone () =
        try
            use child = Process.GetProcessById identifier in child.HasExited
        with :? ArgumentException ->
            true
    Assert.True(Threading.SpinWait.SpinUntil(gone, 2000))
