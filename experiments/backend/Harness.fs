module Trial.Harness

open System
open System.IO
open System.Diagnostics
open System.Reflection
open System.Runtime.CompilerServices
open System.Runtime.Loader
open System.Globalization

let invariant (n: float) =
    n.ToString("F6", CultureInfo.InvariantCulture)

let backends = [| "IL", Trial.IL.generate; "CSharp", Trial.CSharp.generate |]
let names = [| "runList"; "runTree"; "runUpdate"; "runArithmetic" |]
let output = "results"
let artifacts = "artifacts"

let force () =
    GC.Collect()
    GC.WaitForPendingFinalizers()
    GC.Collect()

let check name answer =
    if answer <> Trial.Programs.expected[name] then
        failwithf "%s: got %d, expected %d" name answer Trial.Programs.expected[name]

let generate backend source =
    let _, generator = backends[backend]
    generator "BackendTrial" (Trial.Lower.lower source)

let saveIL _ (bytes: byte[]) =
    let hash = Convert.ToHexString(System.Security.Cryptography.SHA256.HashData(bytes))
    let path = Path.Combine(artifacts, "IL-" + hash + ".dll")

    if not (File.Exists(path)) then
        File.WriteAllBytes(path, bytes)

let load label (bytes: byte[]) =
    let alc = new AssemblyLoadContext(label, true)
    use stream = new MemoryStream(bytes)
    let assembly = alc.LoadFromStream(stream)
    alc, assembly.GetType("Program", true)

let entry (program: Type) name =
    program.GetMethod(name).CreateDelegate<Func<int64>>()

let call (f: Func<int64>) = f.Invoke()

let sample f =
    let before = GC.GetAllocatedBytesForCurrentThread()
    let started = Stopwatch.GetTimestamp()
    let answer = f ()
    let elapsed = Stopwatch.GetElapsedTime(started).TotalMilliseconds
    let allocated = GC.GetAllocatedBytesForCurrentThread() - before
    struct (answer, elapsed, allocated)

let row (writer: StreamWriter) kind backend program run ms bytes =
    writer.WriteLine(String.concat "," [ kind; backend; program; string run; invariant ms; string bytes ])
    writer.Flush()

[<MethodImpl(MethodImplOptions.NoInlining)>]
let reload source backend label =
    let timer = Stopwatch.StartNew()
    let bytes = generate backend source
    let alc, program = load label bytes
    let answer = call (entry program "runArithmetic")
    timer.Stop()
    check "runArithmetic" answer
    let weak = WeakReference(alc)
    alc.Unload()
    timer.Elapsed.TotalMilliseconds, bytes, weak

[<MethodImpl(MethodImplOptions.NoInlining)>]
let correctness backend bytes =
    let alc, program = load "correctness" bytes

    for name in names do
        check name (call (entry program name))

    if call (entry program "probeGeneric") <> 1L then
        failwith "generic capture"

    for name, ordinary, expected, boundary in
        [ "overflow", 41L, 42L, Int64.MaxValue
          "overflowSub", 41L, 40L, Int64.MinValue
          "overflowMul", 21L, 42L, Int64.MaxValue ] do
        let f = program.GetMethod(name).CreateDelegate<Func<int64, int64>>()

        if f.Invoke(ordinary) <> expected then
            failwith "arithmetic boundary"

        try
            f.Invoke(boundary) |> ignore
            failwith "overflow did not crash"
        with :? OverflowException ->
            ()
    // Test all branches, including data payload and untouched record fields.
    let model = program.Assembly.GetType("Model")
    let message = program.Assembly.GetType("Message")
    let m = Activator.CreateInstance(model, Array.init 12 (fun j -> box (int64 j)))

    for tag in
        [ -1L
          0L
          1L
          2L
          3L
          4L
          5L
          6L
          7L
          8L
          9L
          10L
          11L
          12L
          13L
          14L
          15L
          4294967296L ] do
        let msg = Activator.CreateInstance(message, [| box tag; box 19L |])
        let answer = program.GetMethod("update").Invoke(null, [| msg; m |])

        for j in 0..11 do
            let expected =
                int64 j
                + (if tag >= 0L && tag < 15L && tag % 12L = int64 j then
                       19L
                   else
                       0L)

            let actual = model.GetField("f" + string j).GetValue(answer) :?> int64

            if actual <> expected then
                failwithf "%s case %d field %d" backend tag j
    // Sorted insertion is adversarial for an unbalanced dictionary. Validate its full invariant.
    let tree = program.GetMethod("buildTree").Invoke(null, [| box 0L; null |])
    let treeType = tree.GetType()
    let get n (t: obj) = treeType.GetField(n).GetValue(t)

    let rec validate lo hi t =
        if isNull t then
            0L, 0L
        else
            let key = get "key" t :?> int64

            if key <= lo || key >= hi || (get "value" t :?> int64) <> key * 3L then
                failwith "tree ordering/value"

            let lh, lc = validate lo key (get "left" t)
            let rh, rc = validate key hi (get "right" t)
            let height = 1L + max lh rh

            if abs (lh - rh) > 1L || (get "height" t :?> int64) <> height then
                failwith "AVL invariant"

            height, lc + rc + 1L

    let height, count = validate -1L 100000L tree

    if count <> 100000L then
        failwith "tree count"

    let lookup = program.GetMethod("lookup").MakeGenericMethod(typeof<int64>)

    for key in [ -1L; 0L; 32767L; 99999L; 100000L ] do
        let answer = lookup.Invoke(null, [| box key; box -19L; tree |]) :?> int64

        if answer <> (if key >= 0L && key < 100000L then key * 3L else -19L) then
            failwith "lookup boundary"

    alc.Unload()
    height

[<MethodImpl(MethodImplOptions.NoInlining)>]
let speed (writer: StreamWriter) (generated: byte[][]) =
    // First calls use a fresh collectible assembly every sample; warm samples retain one assembly.
    for run in 0..19 do
        for offset in 0..1 do
            let backend = (run + offset) % 2
            let label, _ = backends[backend]
            let alc, program = load ("first" + string run) generated[backend]

            for shift in 0..3 do
                let name = names[(run + shift) % 4]
                let f = entry program name
                force ()
                let struct (answer, ms, bytes) = sample (fun () -> call f)
                check name answer
                row writer "first" label name run ms bytes

            alc.Unload()

        let alc = new AssemblyLoadContext("reference-first", true)

        use stream =
            new MemoryStream(File.ReadAllBytes(typeof<Reference.Programs>.Assembly.Location))

        let reference = alc.LoadFromStream(stream).GetType("Reference.Programs")

        for name, methodName in
            [ "runList", "RunList"
              "runUpdate", "RunUpdate"
              "runArithmetic", "RunArithmetic" ] do
            let f = reference.GetMethod(methodName).CreateDelegate<Func<int64>>()
            force ()
            let struct (answer, ms, bytes) = sample (fun () -> call f)
            check name answer
            row writer "first" "HandCSharp" name run ms bytes

        alc.Unload()

    let loaded =
        [| for backend in 0..1 -> load ("steady" + string backend) generated[backend] |]

    let funcs = [| for _, program in loaded -> names |> Array.map (entry program) |]

    for backend in 0..1 do
        for index in 0..3 do
            for _ in 1..3 do
                check names[index] (call funcs.[backend].[index])

    let reference =
        [| "runList", Func<int64>(Reference.Programs.RunList)
           "runUpdate", Func<int64>(Reference.Programs.RunUpdate)
           "runArithmetic", Func<int64>(Reference.Programs.RunArithmetic) |]

    for name, f in reference do
        for _ in 1..3 do
            check name (call f)

    for run in 0..19 do
        for index in 0..3 do
            for offset in 0..1 do
                let backend = (run + offset) % 2
                force ()
                let struct (answer, ms, bytes) = sample (fun () -> call funcs.[backend].[index])
                check names[index] answer
                row writer "steady" (fst backends[backend]) names[index] run ms bytes

            match reference |> Array.tryFind (fun (n, _) -> n = names[index]) with
            | Some(name, f) ->
                force ()
                let struct (answer, ms, bytes) = sample (fun () -> call f)
                check name answer
                row writer "steady" "HandCSharp" name run ms bytes
            | None -> ()

    for alc, _ in loaded do
        alc.Unload()

[<MethodImpl(MethodImplOptions.NoInlining)>]
let unloadOne source backend index =
    let ms, bytes, weak = reload source backend ("unload" + string index)

    if backend = 0 then
        saveIL ("unload-" + string index) bytes

    ms, weak

let unload (writer: StreamWriter) source =
    let weak = [| ResizeArray<WeakReference>(); ResizeArray<WeakReference>() |]
    force ()
    let before = GC.GetTotalMemory(true)
    let privateBefore = Process.GetCurrentProcess().PrivateMemorySize64

    for index in 0..199 do
        for offset in 0..1 do
            let backend = (index + offset) % 2
            let _, w = unloadOne source backend index
            weak[backend].Add(w)

        if index % 10 = 9 then
            force ()

    force ()
    let after = GC.GetTotalMemory(true)
    let privateAfter = Process.GetCurrentProcess().PrivateMemorySize64

    for backend in 0..1 do
        let alive = weak[backend] |> Seq.filter (fun w -> w.IsAlive) |> Seq.length

        writer.WriteLine(
            sprintf "%s,200,%d,%d,%d,%d,%d" (fst backends[backend]) alive before after privateBefore privateAfter
        )

        if alive <> 0 then
            failwithf "%s retained %d contexts" (fst backends[backend]) alive

    writer.Flush()

[<EntryPoint>]
let main args =
    Directory.CreateDirectory(output) |> ignore
    Directory.CreateDirectory(artifacts) |> ignore

    if args.Length > 0 && args[0] = "--test" then
        sample (fun () -> 0L) |> ignore
        let struct (_, _, bytes) = sample (fun () -> 0L)

        if bytes <> 0L then
            failwithf "measurement overhead: %d bytes" bytes

        for backend in 0..1 do
            let bytes = generate backend (Trial.Programs.makeModule 0)

            if backend = 0 then
                saveIL "test" bytes

            correctness (fst backends[backend]) bytes |> ignore

        printfn "Measurement calibration and correctness passed."
    elif args.Length > 0 && args[0] = "--cold" then
        let backend = int args[1]
        let target = int args[2]
        let source, _, lines = Trial.Programs.fixture target
        let ms, bytes, _ = reload source backend "cold"

        if backend = 0 then
            saveIL (sprintf "cold-%d-%s" target args[3]) bytes

        printfn "cold,%s,%d,%s,%s,0" (fst backends[backend]) lines args[3] (invariant ms)
    else
        File.WriteAllLines(
            Path.Combine(output, "runtime.txt"),
            [| System.Runtime.InteropServices.RuntimeInformation.FrameworkDescription
               System.Runtime.InteropServices.RuntimeInformation.OSDescription
               "processors=" + string Environment.ProcessorCount
               "serverGC=" + string System.Runtime.GCSettings.IsServerGC
               "GC available bytes=" + string (GC.GetGCMemoryInfo().TotalAvailableMemoryBytes)
               "tiered=" + Environment.GetEnvironmentVariable("DOTNET_TieredCompilation") |]
        )

        use writer = new StreamWriter(Path.Combine(output, "samples.csv"))
        writer.WriteLine("kind,backend,program,run,ms,bytes")

        let sources =
            [| for size in [ 1000; 10000 ] do
                   let source, text, lines = Trial.Programs.fixture size
                   File.WriteAllText(Path.Combine(output, sprintf "Fixture%d.elm" size), text)
                   printfn "Fixture: %d lines, %d functions" lines source.Functions.Length
                   yield source, lines |]
        // Warm both complete pipelines before any steady reload samples.
        for source, _ in sources do
            for _ in 1..2 do
                for backend in 0..1 do
                    let _, bytes, _ = reload source backend "warm"

                    if backend = 0 then
                        saveIL "warm" bytes

        for source, lines in sources do
            for run in 0..19 do
                for offset in 0..1 do
                    let backend = (run + offset) % 2
                    force ()
                    let ms, bytes, _ = reload source backend ("reload" + string run)

                    if backend = 0 then
                        saveIL (sprintf "reload-%d-%d" lines run) bytes

                    row writer "reload" (fst backends[backend]) (string lines) run ms 0L

        let source = Trial.Programs.makeModule 0
        let generated = [| for backend in 0..1 -> generate backend source |]

        for backend in 0..1 do
            let again = generate backend source

            if generated[backend] <> again then
                failwithf "%s output is nondeterministic" (fst backends[backend])

            if backend = 0 then
                saveIL "workloads" generated[backend]

            let height = correctness (fst backends[backend]) generated[backend]

            printfn
                "%s correct; AVL height %d; assembly %d bytes"
                (fst backends[backend])
                height
                generated[backend].Length

        speed writer generated
        use unloading = new StreamWriter(Path.Combine(output, "unloading.csv"))
        unloading.WriteLine("backend,reloads,alive,managedBefore,managedAfter,privateBefore,privateAfter")
        // Use the small fixture, not the tiny workload-only module.
        unload unloading (fst sources[0])
        printfn "Measurements complete."

    0
