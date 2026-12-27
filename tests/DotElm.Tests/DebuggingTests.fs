[<Xunit.Collection("serial")>]
module DotElm.Tests.DebuggingTests

open System
open System.IO
open System.Reflection.Metadata
open System.Reflection.PortableExecutable
open System.Security.Cryptography
open System.Text
open DotElm.Cli
open DotElm.Tests.Generated
open DotElm.Tests.Libraries
open Xunit

let private symbols (bytes: byte array) =
    use pe = new PEReader(new MemoryStream(bytes: byte array))
    let entry =
        pe.ReadDebugDirectory() |> Seq.find (fun entry -> entry.Type = DebugDirectoryEntryType.EmbeddedPortablePdb)
    pe.ReadEmbeddedPortablePdbDebugDirectoryData entry

[<Fact>]
let ``release and development images carry deterministic Elm documents and executable lines`` () =
    let file =
        source
            "M"
            "module M exposing (..)\nf : Int -> Int\nf input =\n    let\n        doubled = input + input\n    in\n    doubled + 1\n"
    let bytes = Generated.image [ file ]
    Assert.Equal<byte array>(bytes, Generated.image [ file ])
    use provider = symbols bytes
    let pdb = provider.GetMetadataReader()
    let document =
        pdb.Documents |> Seq.map pdb.GetDocument |> Seq.tryFind (fun doc -> pdb.GetString doc.Name = file.Path)
    let document = document |> Option.defaultWith (fun () -> failwith "the source is not in the debug document")
    Assert.Equal<byte array>(SHA256.HashData(Encoding.UTF8.GetBytes file.Text), pdb.GetBlobBytes document.Hash)
    let points = [
        for handle in pdb.MethodDebugInformation do
            yield! (pdb.GetMethodDebugInformation handle).GetSequencePoints()
    ]
    Assert.Contains(points, fun point -> not point.IsHidden && point.StartLine = 5)
    Assert.Contains(points, fun point -> not point.IsHidden && point.StartLine = 7)
    let names = [ for handle in pdb.LocalVariables -> pdb.GetString (pdb.GetLocalVariable handle).Name ]
    Assert.Contains("doubled", names)
    use pe = new PEReader(new MemoryStream(bytes: byte array))
    let metadata = pe.GetMetadataReader()
    let arguments = [
        for handle in metadata.MethodDefinitions do
            for parameter in (metadata.GetMethodDefinition handle).GetParameters() ->
                metadata.GetString (metadata.GetParameter parameter).Name
    ]
    Assert.Contains("input", arguments)

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``C sharp caller and Elm callback faults name the Elm line`` callback =
    let body =
        if callback then "f input = List.map (\\n -> modBy 0 n) [input] |> List.sum\n" else "f input = modBy 0 input\n"
    let file = source "M" ("module M exposing (f)\nf : Int -> Int\n" + body)
    let running = Generated.Running(Generated.image [ file ])
    try
        running.Start()
        let f = running.Assembly.GetType("M").GetMethod("f").CreateDelegate<Func<int64, int64>>()
        let error = Assert.Throws<DotElm.ElmFault>(fun () -> DotElm.DebugHost.Caller.Invoke(f, 7L) |> ignore)
        Assert.True(error.StackTrace.Contains("src/M.elm:line 3"), error.StackTrace)
        Assert.Contains("Elm source: src/M.elm:line 3", error.ToString())
        Assert.Contains("DotElm.DebugHost.Caller.Invoke", error.StackTrace)
        if callback then
            let frames = System.Diagnostics.StackTrace(error, true).GetFrames()
            Assert.Contains(frames, fun frame -> frame.GetFileName() = "src/M.elm" && frame.GetFileLineNumber() = 3)
    finally
        running.Context.Unload()

[<Fact>]
let ``a build can give debuggers whole paths while faults keep the short one`` () =
    let file = source "M" "module M exposing (f)\nf : Int -> Int\nf input = modBy 0 input\n"
    let build place =
        let folder = Directory.CreateTempSubdirectory "dotelm-paths-"
        try
            let path = Path.Combine(folder.FullName, file.Path)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllText(path, file.Text)
            Assembled.build place "Paths" folder.FullName own [ file ] Assembled.Call
            |> Result.defaultWith (Diagnostics.text >> failwith)
        finally
            folder.Delete true
    let documents (image: byte array) =
        use provider = symbols image
        let pdb = provider.GetMetadataReader()
        [ for handle in pdb.Documents -> pdb.GetString (pdb.GetDocument handle).Name ]
    let whole = build (fun path -> "/work/app/" + path)
    Assert.Contains("/work/app/" + file.Path, documents whole)
    Assert.DoesNotContain(file.Path, documents whole)
    Assert.Contains(file.Path, documents (build id))
    let call = System.Reflection.Assembly.Load(whole).GetType("M").GetMethod("f").CreateDelegate<Func<int64, int64>>()
    let fault = Assert.Throws<DotElm.ElmFault>(fun () -> call.Invoke 1L |> ignore)
    Assert.Contains(file.Path, fault.Message)
    Assert.DoesNotContain("/work/app/", fault.Message)
