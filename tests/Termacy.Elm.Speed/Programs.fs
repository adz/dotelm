/// Times compiled programs against the same ones written in C# by hand, and how long making an assembly takes.
module Termacy.Elm.Speed.Programs

open System
open System.Diagnostics
open System.IO
open System.Runtime.Loader
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Generate

let private expected =
    [ "runArithmetic", 503993435L
      "runUpdate", 1000000L
      "runList", 375006750021L
      "runListWithCore", 375006750021L
      "runTree", 14999850000L ]

let private summary (samples: float list) =
    let sorted = samples |> List.sort |> Array.ofList
    $"%8.2f{sorted[sorted.Length / 2]} [%.2f{sorted[0]} to %.2f{sorted[sorted.Length - 1]}]"

let private timed work =
    GC.Collect()
    GC.WaitForPendingFinalizers()
    GC.Collect()
    let before = GC.GetAllocatedBytesForCurrentThread()
    let clock = Stopwatch.StartNew()
    let result = work ()
    clock.Stop()
    result, clock.Elapsed.TotalMilliseconds, GC.GetAllocatedBytesForCurrentThread() - before

/// Ways to lower all modules, and to make an assembly with every definition of the application.
let private assemble catalog (files: SourceFile list) =
    let snapshot, reply =
        Session.empty catalog |> Session.update 1L (List.map Session.Replace files)

    if not reply.Diagnostics.IsEmpty then
        failwith (Diagnostics.text reply.Diagnostics)

    let library = Library.load [ typeof<Termacy.Elm.Core.Order>.Assembly ]

    let lower () =
        Session.modules snapshot
        |> Map.map (fun _ item -> Core.Lower.run (Bootstrap.meanings catalog) reply.Interfaces item)

    let roots =
        [ for KeyValue(id, item) in lower () do
              if id.Package = "app" then
                  for _, members in item.Definitions do
                      for definition in members -> definition.Name ]

    let make modules =
        match Emit.run "Program" library (Bootstrap.contents catalog) modules roots None with
        | Ok image -> image
        | Error problems -> failwith (String.Join("\n", problems))

    lower, make

let run catalog (application: SourceFile list) =
    let home =
        { Package = "app"
          Name = [ "Programs" ] }

    let source =
        File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "Programs.elm"))

    let lower, make =
        assemble
            catalog
            [ { Id = home
                Path = "Programs.elm"
                Text = source } ]

    let context = AssemblyLoadContext("programs", true)
    let image = context.LoadFromStream(new MemoryStream(make (lower ())))
    (Activator.CreateInstance(image.GetType "Image") :?> Termacy.Elm.ElmImage).Start()

    printfn
        "milliseconds         Elm, median [range]             C# by hand                      ratio   Elm bytes    C# bytes"

    for name, answer in expected do
        let compiled =
            image.GetType("Programs").GetMethod(name).CreateDelegate<Func<Termacy.Elm.Unit, int64>>()

        let reference =
            match
                typeof<Reference.Programs>
                    .GetMethod(
                        if name = "runListWithCore" then
                            "RunList"
                        else
                            string (Char.ToUpperInvariant name[0]) + name.Substring 1
                    )
            with
            | null -> None
            | found -> Some(found.CreateDelegate<Func<int64>>())

        let mine = ResizeArray<float>()
        let theirs = ResizeArray<float>()
        let mutable myBytes, theirBytes = 0L, 0L

        for round in -3 .. 20 do
            let ours () =
                let found, time, bytes = timed (fun () -> compiled.Invoke(Termacy.Elm.Unit()))

                if found <> answer then
                    failwith $"{name} gave {found}, not {answer}."

                if round > 0 then
                    mine.Add time

                myBytes <- bytes

            let hand () =
                match reference with
                | Some reference ->
                    let found, time, bytes = timed reference.Invoke

                    if found <> answer then
                        failwith $"{name} in C# gave {found}, not {answer}."

                    if round > 0 then
                        theirs.Add time

                    theirBytes <- bytes
                | None -> ()

            if round % 2 = 0 then
                ours ()
                hand ()
            else
                hand ()
                ours ()

        let median (items: ResizeArray<float>) =
            (items |> Seq.sort |> Array.ofSeq)[items.Count / 2]

        let other, ratio =
            if theirs.Count = 0 then
                "-", "-"
            else
                summary (List.ofSeq theirs), $"%.2f{median mine / median theirs}"

        printfn $"%-18s{name} %-32s{summary (List.ofSeq mine)} %-32s{other} %-5s{ratio} %12d{myBytes} %12d{theirBytes}"

    let lower, make = assemble catalog application

    let rounds =
        [ for _ in 0..5 ->
              let modules, lowering, _ = timed lower
              let image, making, _ = timed (fun () -> make modules)
              image.Length, lowering, making ]

    let show name pick =
        let times = List.map pick rounds
        printfn $"%-18s{name} {summary (List.tail times)}, first time %.0f{times.Head}"

    let size, _, _ = rounds.Head
    printfn $"\nAll 100,000 lines as one assembly of {size / 1024} KB"
    show "to core" (fun (_, time, _) -> time)
    show "to .NET" (fun (_, _, time) -> time)
