module Termacy.Elm.Tests.DebuggingTests

open System
open System.IO
open System.Reflection.Metadata
open System.Reflection.PortableExecutable
open System.Security.Cryptography
open System.Text
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.GenerateTests
open Xunit

let private symbols bytes =
    use pe = new PEReader(new MemoryStream(bytes: byte array))

    let entry =
        pe.ReadDebugDirectory()
        |> Seq.find (fun entry -> entry.Type = DebugDirectoryEntryType.EmbeddedPortablePdb)

    pe.ReadEmbeddedPortablePdbDebugDirectoryData entry

[<Fact>]
let ``release and development images carry deterministic Elm documents and executable lines`` () =
    let file =
        source
            "M"
            "module M exposing (..)\nf : Int -> Int\nf input =\n    let\n        doubled = input + input\n    in\n    doubled + 1\n"

    let modules = lower [ file ]
    let roots = [ { Module = file.Id; Name = "f" } ]

    let release () =
        Generated.image (Bootstrap.contents catalog.Value) modules roots

    let bytes = release ()
    Assert.Equal<byte array>(bytes, release ())
    let bundle = Generated.bundle (Bootstrap.contents catalog.Value) modules roots

    for KeyValue(_, image) in bundle.Assemblies do
        use provider = symbols image
        provider.GetMetadataReader() |> ignore

    let mutable matching = 0

    for bytes in [ bytes; bundle.Assemblies["Elm.Module.M"] ] do
        use provider = symbols bytes
        let pdb = provider.GetMetadataReader()

        let document =
            pdb.Documents
            |> Seq.map pdb.GetDocument
            |> Seq.tryFind (fun doc -> pdb.GetString doc.Name = file.Path)

        match document with
        | None -> ()
        | Some document ->
            matching <- matching + 1
            Assert.Equal<byte array>(SHA256.HashData(Encoding.UTF8.GetBytes file.Text), pdb.GetBlobBytes document.Hash)

            let points =
                [ for handle in pdb.MethodDebugInformation do
                      yield! (pdb.GetMethodDebugInformation handle).GetSequencePoints() ]

            Assert.Contains(points, fun point -> not point.IsHidden && point.StartLine = 5)
            Assert.Contains(points, fun point -> not point.IsHidden && point.StartLine = 7)

            let names =
                [ for handle in pdb.LocalVariables -> pdb.GetString (pdb.GetLocalVariable handle).Name ]

            Assert.Contains("doubled", names)

    Assert.Equal(2, matching)
    use pe = new PEReader(new MemoryStream(bytes))
    let metadata = pe.GetMetadataReader()

    let arguments =
        [ for handle in metadata.MethodDefinitions do
              for parameter in (metadata.GetMethodDefinition handle).GetParameters() ->
                  metadata.GetString (metadata.GetParameter parameter).Name ]

    Assert.Contains("input", arguments)

[<Theory>]
[<InlineData(false, false)>]
[<InlineData(true, false)>]
[<InlineData(false, true)>]
[<InlineData(true, true)>]
let ``C sharp caller and Elm callback faults name the Elm line`` development callback =
    let body =
        if callback then
            "f input = List.map (\\n -> modBy 0 n) [input] |> List.sum\n"
        else
            "f input = modBy 0 input\n"

    let file = source "M" ("module M exposing (f)\nf : Int -> Int\n" + body)
    let modules = lower [ file ]
    let roots = [ { Module = file.Id; Name = "f" } ]
    let contents = Bootstrap.contents catalog.Value

    let running =
        if development then
            Generated.Running(Generated.bundle contents modules roots)
        else
            Generated.Running(Generated.image contents modules roots |> verified)

    try
        running.Start()

        let f =
            running.Assembly.GetType("M").GetMethod("f").CreateDelegate<Func<int64, int64>>()

        let error =
            Assert.Throws<Termacy.Elm.ElmFault>(fun () -> Termacy.Elm.DebugHost.Caller.Invoke(f, 7L) |> ignore)

        Assert.True(error.StackTrace.Contains("src/M.elm:line 3"), error.StackTrace)
        Assert.Contains("Elm source: src/M.elm:line 3", error.ToString())
        Assert.Contains("Termacy.Elm.DebugHost.Caller.Invoke", error.StackTrace)

        if callback then
            let frames = System.Diagnostics.StackTrace(error, true).GetFrames()
            Assert.Contains(frames, fun frame -> frame.GetFileName() = "src/M.elm" && frame.GetFileLineNumber() = 3)
    finally
        running.Context.Unload()

[<Fact>]
let ``a comment edit updates its checksum without regenerating an unchanged importer`` () =
    let original = source "M" "module M exposing (f)\nf : Int -> Int\nf x = x + 1\n"

    let importer =
        source "Caller" "module Caller exposing (f)\nimport M\nf : Int -> Int\nf x = M.f x\n"

    let roots = [ { Module = importer.Id; Name = "f" } ]

    let build snapshot (reply: Session.Reply) cache =
        Assert.Empty reply.Diagnostics

        match
            Termacy.Elm.Compiler.Build.incremental
                "Comment"
                Generated.library
                catalog.Value
                snapshot
                reply.Interfaces
                roots
                None
                cache
                false
        with
        | Ok result -> result
        | Error errors -> failwith (String.concat "\n" errors)

    let snapshot, reply =
        Session.empty catalog.Value
        |> Session.update 1L [ Session.Replace original; Session.Replace importer ]

    let cache, first, _ = build snapshot reply Termacy.Elm.Compiler.Build.empty

    let changed =
        { original with
            Text = original.Text + "-- a comment after every executable line\n" }

    let snapshot, reply = Session.update 2L [ Session.Replace changed ] snapshot
    let _, updated, work = build snapshot reply cache
    Assert.Equal<ModuleId list>([ original.Id ], work.Compiled)
    Assert.Same(first.Assemblies["Elm.Module.Caller"], updated.Assemblies["Elm.Module.Caller"])

    let snapshot, reply =
        Session.empty catalog.Value
        |> Session.update 1L [ Session.Replace changed; Session.Replace importer ]

    let _, cold, _ = build snapshot reply Termacy.Elm.Compiler.Build.empty
    Assert.NotEqual<byte array>(first.Assemblies["Elm.Module.M"], updated.Assemblies["Elm.Module.M"])

    for KeyValue(name, bytes) in cold.Assemblies do
        Assert.Equal<byte array>(bytes, updated.Assemblies[name])

    use provider = symbols updated.Assemblies["Elm.Module.M"]
    let pdb = provider.GetMetadataReader()

    let document =
        pdb.Documents
        |> Seq.map pdb.GetDocument
        |> Seq.find (fun doc -> pdb.GetString doc.Name = changed.Path)

    Assert.Equal<byte array>(SHA256.HashData(Encoding.UTF8.GetBytes changed.Text), pdb.GetBlobBytes document.Hash)

[<Fact>]
let ``an entry alias refreshes source metadata after a private edit`` () =
    let target = source "T" "module T exposing (p)\np : Int\np = 1\n"
    let alias = source "A" "module A exposing (k)\nimport T\nk : Int\nk = T.p\n"
    let roots = [ { Module = alias.Id; Name = "k" } ]

    let build snapshot (reply: Session.Reply) cache =
        Assert.Empty reply.Diagnostics

        match
            Termacy.Elm.Compiler.Build.incremental
                "Alias"
                Generated.library
                catalog.Value
                snapshot
                reply.Interfaces
                roots
                None
                cache
                false
        with
        | Ok result -> result
        | Error errors -> failwith (String.concat "\n" errors)

    let snapshot, reply =
        Session.empty catalog.Value
        |> Session.update 1L [ Session.Replace target; Session.Replace alias ]

    let cache, _, _ = build snapshot reply Termacy.Elm.Compiler.Build.empty

    let changed =
        { alias with
            Text = alias.Text.Replace("k : Int", "privateValue = 3\nk : Int") }

    let snapshot, reply = Session.update 2L [ Session.Replace changed ] snapshot
    let _, updated, work = build snapshot reply cache
    Assert.Equal<ModuleId list>([ alias.Id ], work.Compiled)

    let snapshot, reply =
        Session.empty catalog.Value
        |> Session.update 1L [ Session.Replace target; Session.Replace changed ]

    let _, cold, _ = build snapshot reply Termacy.Elm.Compiler.Build.empty
    Assert.Equal<byte array>(cold.Assemblies["Alias"], updated.Assemblies["Alias"])

type Measurements(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    member _.``warm edits report their symbol cost without changing executable IL``() =
        let make version =
            let functions =
                [ for index in 0..199 ->
                      $"f{index} : Int -> Int\nf{index} input =\n    let kept = input + {index}\n    in kept + {version}\n" ]

            source "M" ("module M exposing (..)\n" + String.concat "" functions)

        let importer =
            source "Caller" "module Caller exposing (run)\nimport M\nrun : Int -> Int\nrun n = M.f199 n\n"

        let roots = [ { Module = importer.Id; Name = "run" } ]

        let initial, reply =
            Session.empty catalog.Value
            |> Session.update 1L [ Session.Replace(make 1); Session.Replace importer ]

        let build snapshot (reply: Session.Reply) cache =
            Assert.Empty reply.Diagnostics

            match
                Termacy.Elm.Compiler.Build.incremental
                    "Edit"
                    Generated.library
                    catalog.Value
                    snapshot
                    reply.Interfaces
                    roots
                    None
                    cache
                    false
            with
            | Ok result -> result
            | Error errors -> failwith (String.concat "\n" errors)

        let mutable snapshot = initial
        let mutable cache, _, _ = build snapshot reply Termacy.Elm.Compiler.Build.empty
        let elapsed = ResizeArray<float>()
        let mutable last = Unchecked.defaultof<Termacy.Elm.Compiler.Incremental.Bundle>

        for version in 2..17 do
            let timer = System.Diagnostics.Stopwatch.StartNew()

            let next, reply =
                Session.update (int64 version) [ Session.Replace(make version) ] snapshot

            let updated, bundle, work = build next reply cache
            timer.Stop()
            Assert.Equal<ModuleId list>([ (make version).Id ], work.Compiled)
            use loaded = Termacy.Elm.Compiler.Incremental.load bundle

            let call =
                loaded.Assembly.GetType("Caller").GetMethod("run").CreateDelegate<Func<int64, int64>>()

            Assert.Equal(199L + int64 version + 7L, call.Invoke 7L)

            if version > 5 then
                elapsed.Add timer.Elapsed.TotalMilliseconds

            snapshot <- next
            cache <- updated
            last <- bundle

        let sorted = elapsed |> Seq.sort |> Array.ofSeq

        output.WriteLine(
            $"1001-line implementation edit + unchanged importer, 12 warm samples: median {sorted[sorted.Length / 2]:F3} ms, min {sorted[0]:F3}, max {sorted[sorted.Length - 1]:F3}"
        )

        let folder = Environment.GetEnvironmentVariable "TERMACY_DEBUG_MEASURE"

        if not (String.IsNullOrEmpty folder) then
            Directory.CreateDirectory folder |> ignore

            let release =
                Generated.image (Bootstrap.contents catalog.Value) (lower [ make 17; importer ]) roots
                |> verified

            for KeyValue(name, bytes) in last.Assemblies.Add("Release", release) do
                use pe = new PEReader(new MemoryStream(bytes))
                let metadata = pe.GetMetadataReader()
                use il = new MemoryStream()

                for handle in metadata.MethodDefinitions do
                    let method = metadata.GetMethodDefinition handle

                    if method.RelativeVirtualAddress <> 0 then
                        let body = pe.GetMethodBody method.RelativeVirtualAddress
                        il.Write(body.GetILBytes())

                File.WriteAllText(
                    Path.Combine(folder, name + ".il.sha256"),
                    Convert.ToHexString(SHA256.HashData(il.ToArray()))
                )

                File.WriteAllBytes(Path.Combine(folder, name + ".dll"), bytes)

[<Fact>]
let ``a build can give debuggers whole paths while faults keep the short one`` () =
    let file =
        source "M" "module M exposing (f)\nf : Int -> Int\nf input = modBy 0 input\n"

    let build place =
        match
            Termacy.Elm.Compiler.Build.programAt
                place
                "Paths"
                catalog.Value
                [ typeof<Termacy.Elm.Core.Order>.Assembly ]
                [ file ]
                Termacy.Elm.Compiler.Build.Purpose.Call
        with
        | Ok image -> image
        | Error problems -> failwith problems

    let documents image =
        use provider = symbols image
        let pdb = provider.GetMetadataReader()
        [ for handle in pdb.Documents -> pdb.GetString (pdb.GetDocument handle).Name ]

    let whole = build (fun path -> "/work/app/" + path)
    Assert.Contains("/work/app/" + file.Path, documents whole)
    Assert.DoesNotContain(file.Path, documents whole)
    Assert.Contains(file.Path, documents (build id))

    let call =
        System.Reflection.Assembly.Load(whole).GetType("M").GetMethod("f").CreateDelegate<Func<int64, int64>>()

    let fault = Assert.Throws<Termacy.Elm.ElmFault>(fun () -> call.Invoke 1L |> ignore)
    Assert.Contains(file.Path, fault.Message)
    Assert.DoesNotContain("/work/app/", fault.Message)
