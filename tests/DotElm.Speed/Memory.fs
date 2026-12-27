/// Measures how much memory the compiler takes at most for each kind of question about a large project.
module DotElm.Speed.Memory

open System
open System.Diagnostics
open System.Runtime.InteropServices
open DotElm.Cli

[<DllImport("libc")>]
extern int private getrusage(int who, nativeint used)

/// The most memory that any program took which this process started and waited for, in MB.
let private most () =
    let children = -1
    let used = Marshal.AllocHGlobal 1024
    try
        if getrusage (children, used) <> 0 then failwith "The system does not tell how much memory was used."
        // Two times of 16 bytes come before it.
        let size = Marshal.ReadInt64(used, 32)
        if OperatingSystem.IsMacOS() then size >>> 20 else size >>> 10
    finally
        Marshal.FreeHGlobal used

/// Each question with its limit in MB. The system only tells the most of all questions so far, so they are in the order
/// of their limits: a question that passes its own is then always noticed.
let private limits = [
    "check", 400L
    "editor modules", 400L
    "docpages", 400L
    "dotnet", 600L
]

/// In a process that has started no program yet, and with a compiler that is there already.
let run (library: Native.Own) project texts =
    if Native.isFirst () then failwith "The compiler has to be made first."
    let passed = [
        for wish, limit in limits do
            let clock = Stopwatch.StartNew()
            let answer =
                if wish = "dotnet" then
                    Native.assembly project library Project.Part.Program texts wish
                    |> Host.run
                    |> Result.map (function
                        | Ok(text, _) -> text.Length
                        | Error refusal -> failwith $"{wish}: {refusal}")
                else
                    Native.said project library Project.Part.Program texts wish
                    |> Host.run
                    |> Result.map String.length
            let size = answer |> Result.defaultWith (fun reason -> failwith $"{wish}: {reason}")
            let used = most ()
            printfn "%-20s %6d MB of %6d, %5.1f s, %d letters" wish used limit clock.Elapsed.TotalSeconds size
            if used > limit then wish
    ]
    if not passed.IsEmpty then
        eprintfn "Over the limit of memory: %s." (String.Join(", ", passed))
    passed.Length
