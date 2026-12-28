module DotElm.Tests.ConversationTests

open System
open System.Diagnostics
open System.IO
open DotElm.Programs
open Xunit

/// Where the shell finds its programs, which is not the same place on every Linux.
let private path = "PATH", Environment.GetEnvironmentVariable "PATH"

let private settings script = {
    Program = "/bin/sh"
    Arguments = [ "-c"; script ]
    Environment = [ path; "GIVEN", "yes" ]
    Names = (TestSurroundings.current ()).Names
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
let ``a child is started without the names it is told to hide`` () =
    let name = "DOTELM_VERIFY_SENTINEL"
    let before = Environment.GetEnvironmentVariable name
    Environment.SetEnvironmentVariable(name, "private application value")
    try
        let hidden = (TestSurroundings.current ()).Names
        let visible = {
            settings "read -r line; printf '%s' \"${DOTELM_VERIFY_SENTINEL-unset}\"" with
                Names = hidden
                Environment = [ path ]
        }
        use it = new Conversation(visible)
        Assert.Equal(Ok "unset", it.Ask("", 5000))
    finally
        Environment.SetEnvironmentVariable(name, before)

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
    // It keeps what it took and never answers. The ':' keeps the shell from becoming the 'sleep' and giving it back.
    // One that is done sooner than anyone looks was not stopped, but finished.
    let greedy = {
        settings "read -r line; x=$(head -c 50000000 /dev/zero | tr '\\0' x); sleep 60; :" with
            MemoryBytes = Some 20000000L
    }
    use it = new Conversation(greedy)
    match it.Ask("?", 20000) with
    | Error Ended.TooMuchMemory -> ()
    | other -> failwith $"%A{other}"

/// On a busy computer a program waits for its turn, and that is not its fault.
[<Fact>]
let ``only the time that it works itself is counted`` () =
    let idle _ = { Memory = 0L; Processor = TimeSpan.Zero }
    use it = new Conversation(settings ("sleep 1; echo ready"), idle)
    Assert.Equal(Ok "ready", it.Hear 400)

[<Fact>]
let ``one that works for ever is stopped when its time is used`` () =
    let watch = Stopwatch.StartNew()
    use it = new Conversation(settings "echo ready; read -r line; while :; do :; done")
    Assert.Equal(Ok "ready", it.Hear 5000)
    Assert.Equal(Error Ended.NoReplyInTime, it.Ask("?", 5000))
    // Far less than the limit for one that only waits, which is 30 seconds here.
    Assert.InRange(watch.Elapsed.TotalSeconds, 4., 25.)

/// For an instant after its start, Linux can report the memory of the program that started it.
[<Fact>]
let ``it is not stopped for memory that is reported once, when it has just started`` () =
    let looks = ref 0
    let used _ =
        looks.Value <- looks.Value + 1
        { Memory = (if looks.Value = 1 then 2000L else 10L); Processor = TimeSpan.Zero }
    let modest = { settings ("sleep 0.3; echo ready; " + echo) with MemoryBytes = Some 1000L }
    use it = new Conversation(modest, used)
    Assert.Equal(Ok "ready", it.Hear 5000)
    Assert.Equal(Ok "<1>", it.Ask("1", 5000))
    Assert.True(looks.Value > 1)

[<Fact>]
let ``no memory is counted for a program that could not start`` () =
    use missing = new Conversation({ settings "" with Program = "/no/such/program"; MemoryBytes = Some 1L })
    match missing.Ask("?", 5000) with
    | Error(Ended.NotStarted _) -> ()
    | other -> failwith $"%A{other}"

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
