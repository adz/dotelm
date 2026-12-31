/// Times compiled programs against the same ones written in C# by hand, and how long making an assembly takes.
module DotElm.Speed.Programs

open System
open System.Diagnostics
open System.IO
open System.Runtime.Loader
open DotElm.Cli
open DotElm.Cli.Sources

let private expected = [
    "runArithmetic", 503993435L
    "runUpdate", 1000000L
    "runList", 375006750021L
    "runListWithCore", 375006750021L
    "runTree", 14999850000L
    "runDict", 9999997508L
    "runDictOfStrings", 416672L
    "runSet", 833416666L
    "runArray", 10000194443L
    "runItems", 500100L
    "runText", 200167780L
]

let private own: Native.Own = {
    RepeatedImports = Settings.RepeatedImports.Refused
    Unwritten = Settings.Unwritten.NotAsked
    Folders = []
    Code = []
    Listed = None
    IsLibrary = false
}

let private summary (samples: float list) =
    let sorted = samples |> List.sort |> Array.ofList
    $"%8.2f{sorted[sorted.Length / 2]} [%.2f{sorted[0]} to %.2f{sorted[sorted.Length - 1]}]"

let private timed work =
    GC.Collect()
    GC.WaitForPendingFinalizers()
    GC.Collect()
    let before = GC.GetAllocatedBytesForCurrentThread()
    let started = Stopwatch.GetTimestamp()
    let result = work ()
    let elapsed = Stopwatch.GetElapsedTime started
    result, elapsed.TotalMilliseconds, GC.GetAllocatedBytesForCurrentThread() - before

let private assemble folder (sources: SourceFile list) =
    let texts = sources |> List.map (fun item -> item.Path, item.Text)
    Assembled.withTexts "Program" folder own sources texts |> Result.defaultWith (Diagnostics.text >> failwith)

type Measurement = { Name: string; Elm: (float * int64) array; Hand: (float * int64) array; Changing: float array }

let median (items: float array) = (Array.sort items)[items.Length / 2]

/// Times one program and those in C# by hand that do the same, taking turns.
let private compare includeHand rounds (image: System.Reflection.Assembly) (name, answer) =
    let compiled = image.GetType("Programs").GetMethod(name).CreateDelegate<Func<DotElm.Unit, int64>>()
    let byHand (kind: System.Type) =
        let name = if name = "runListWithCore" then "runList" else name
        match kind.GetMethod(string (Char.ToUpperInvariant name[0]) + name.Substring 1) with
        | null -> None
        | found -> Some(found.CreateDelegate<Func<int64>>())
    let reference = if includeHand then byHand typeof<Reference.Programs> else None
    let changing = byHand typeof<Reference.Changing>
    let mine, theirs, inPlace = ResizeArray<_>(), ResizeArray<_>(), ResizeArray<_>()
    let measure label work =
        let found, time, bytes = timed work
        if found <> answer then failwith $"{name} ({label}) gave {found}, not {answer}."
        time, bytes
    for round in -3 .. rounds do
        let ours () =
            let found = measure "Elm" (fun () -> compiled.Invoke(DotElm.Unit()))
            if round > 0 then mine.Add found
        let hand label (work: Func<int64> option) keep =
            work
            |> Option.iter (fun work ->
                let found = measure label work.Invoke
                if round > 0 then keep found)
        if round % 2 = 0 then ours ()
        hand "C# in place" changing (fst >> inPlace.Add)
        if round % 2 <> 0 then ours ()
        hand "C#" reference theirs.Add
    { Name = name; Elm = mine.ToArray(); Hand = theirs.ToArray(); Changing = inPlace.ToArray() }

let private showComparison found =
    let mine = Array.map fst found.Elm
    let other, ratio, theirBytes =
        if Array.isEmpty found.Hand then
            "-", "-", 0L
        else
            let times = Array.map fst found.Hand
            summary (List.ofArray times), $"%.2f{median mine / median times}", snd (Array.last found.Hand)
    let fastest, distance =
        if Array.isEmpty found.Changing then
            "-", "-"
        else
            $"%.2f{median found.Changing}", $"%.1f{median mine / median found.Changing}"
    let compared = $"%-18s{found.Name} %-32s{summary (List.ofArray mine)} %-32s{other} %-5s{ratio}"
    printfn $"{compared} %8s{fastest} %6s{distance} %d{snd (Array.last found.Elm)} %d{theirBytes}"

let private withAssembly work =
    let home = { Package = "app"; Name = [ "Programs" ] }
    let text = File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "Programs.elm"))
    let source: SourceFile = { Id = home; Path = "Programs.elm"; Text = text }
    let folder = Directory.CreateTempSubdirectory("dotelm-speed-programs-").FullName
    try
        let image = assemble folder [ source ]
        let context = AssemblyLoadContext("programs", true)
        use stream = new MemoryStream(image)
        try
            let assembly = context.LoadFromStream(stream)
            (Activator.CreateInstance(assembly.GetType "Image") :?> DotElm.ElmImage).Start()
            work folder assembly
        finally
            context.Unload()
    finally
        Directory.Delete(folder, true)

let steady () = withAssembly (fun _ assembly -> List.map (compare false 12 assembly) expected)

let run (application: SourceFile list) =
    withAssembly (fun folder assembly ->
        printfn
            "%-18s%-32s %-32s %-5s %8s %6s bytes"
            "milliseconds"
            " Elm, median [range]"
            " C# by hand"
            "ratio"
            "in place"
            "ratio"
        for name, answer in expected do
            compare true 20 assembly (name, answer) |> showComparison
        let rounds = [
            for _ in 0..5 ->
                let watch = Stopwatch.StartNew()
                let made = assemble folder application
                watch.Elapsed.TotalMilliseconds, made.Length
        ]
        let show name pick =
            let times = List.map pick rounds
            printfn $"%-18s{name} {summary (List.tail times)}, first time %.0f{times.Head}"
        let _, size = rounds.Head
        printfn $"\nAll 100,000 lines as one assembly of {size / 1024} KB"
        show "to .NET" fst)
