/// Programs as .NET assemblies: made, checked by .NET's own verifier, loaded and run.
module Termacy.Elm.Tests.Generated

open System
open System.Collections.Concurrent
open System.IO
open System.Reflection
open System.Reflection.Metadata
open System.Reflection.PortableExecutable
open System.Runtime.Loader
open System.Security.Cryptography
open ILVerify
open Termacy.Elm
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Generate

let library = Library.load [ typeof<Termacy.Elm.Core.Order>.Assembly ]

let private captureLock = obj ()
let private captureImage (image: byte array) =
    match Environment.GetEnvironmentVariable "TERMACY_COMPARE_IMAGES" with
    | null
    | "" -> ()
    | folder ->
        // Content names make capture independent of xUnit's parallel test order.
        let name = Convert.ToHexStringLower(SHA256.HashData image) + ".dll"
        lock captureLock (fun () ->
            Directory.CreateDirectory folder |> ignore
            let path = Path.Combine(folder, name)
            if not (File.Exists path) then File.WriteAllBytes(path, image))

let private known = ConcurrentDictionary<string, PEReader>()
let private resolver =
    let find (name: string) =
        known.GetOrAdd(
            name,
            fun name ->
                let path =
                    [ Path.GetDirectoryName typeof<obj>.Assembly.Location; AppContext.BaseDirectory ]
                    |> List.map (fun folder -> Path.Combine(folder, name + ".dll"))
                    |> List.find File.Exists
                new PEReader(new MemoryStream(File.ReadAllBytes path))
        )
    { new IResolver with
        member _.ResolveAssembly name = find name.Name
        member _.ResolveModule(_, _) = null
    }

/// What .NET's verifier says against an assembly. Nothing is let through.
let verifyReferences (references: Map<string, byte array>) (image: byte array) : string list =
    captureImage image
    references |> Map.iter (fun _ bytes -> captureImage bytes)
    let readers = references |> Map.map (fun _ bytes -> new PEReader(new MemoryStream(bytes)))
    let resolver =
        { new IResolver with
            member _.ResolveAssembly name =
                match Map.tryFind name.Name readers with
                | Some reader -> reader
                | None -> resolver.ResolveAssembly name
            member _.ResolveModule(owner, name) = resolver.ResolveModule(owner, name)
        }
    let verifier = Verifier resolver
    verifier.SetSystemModuleName(AssemblyNameInfo "System.Private.CoreLib")
    use reader = new PEReader(new MemoryStream(image))
    let metadata = reader.GetMetadataReader()
    [
        for problem in verifier.Verify reader ->
            let where =
                if problem.Method.IsNil then
                    ""
                else
                    let method = metadata.GetMethodDefinition problem.Method
                    $"{metadata.GetString (metadata.GetTypeDefinition(method.GetDeclaringType())).Name}.{metadata.GetString method.Name}: "
            let arguments =
                match problem.ErrorArguments with
                | null -> ""
                | items -> String.Join(", ", items |> Array.map (fun item -> $"{item.Name} = {item.Value}"))
            $"{where}{problem.Code} {problem.Message} {arguments}"
    ]
    |> fun problems ->
        for KeyValue(_, reader) in readers do
            reader.Dispose()
        problems

let verify image = verifyReferences Map.empty image

let private load image =
    captureImage image
    let context = AssemblyLoadContext("program", true)
    context, context.LoadFromStream(new MemoryStream(image: byte array))

type Running private (loaded: AssemblyLoadContext * Assembly) =
    let context, assembly = loaded
    let program = Activator.CreateInstance(assembly.GetType "Image") :?> ElmImage
    new(image: byte array) = Running(load image)
    new(bundle: Incremental.Bundle) =
        bundle.Assemblies |> Map.iter (fun _ bytes -> captureImage bytes)
        let loaded = Incremental.load bundle
        Running((loaded.Context, loaded.Assembly))
    member _.Assembly = assembly
    member _.Program = program
    member _.Context = context
    member _.Start() = program.Start()
    /// A module's value. One that could be any number is an `Int`.
    member _.Value(home: string, name: string) : obj * System.Type =
        let home = assembly.GetType home
        match home.GetProperty name with
        | null ->
            let method = home.GetMethod name
            let method = method.MakeGenericMethod(method.GetGenericArguments() |> Array.map (fun _ -> typeof<int64>))
            method.Invoke(null, BindingFlags.DoNotWrapExceptions, null, [||], null), method.ReturnType
        | found ->
            found.GetGetMethod().Invoke(null, BindingFlags.DoNotWrapExceptions, null, [||], null), found.PropertyType
    member this.Show(home, name) =
        let value, kind = this.Value(home, name)
        typeof<Display>.GetMethod("Of").MakeGenericMethod(kind).Invoke(null, [| value |]) :?> string

let image contents modules roots =
    match Emit.run "Program" library contents modules roots None with
    | Error problems -> failwith (String.Join("\n", problems))
    | Ok image ->
        captureImage image
        image

let bundle contents modules roots =
    match Incremental.build "Program" library contents modules roots None Map.empty Incremental.empty false with
    | Error problems -> failwith (String.Join("\n", problems))
    | Ok(_, bundle, _) ->
        for KeyValue(_, bytes) in bundle.Assemblies do
            match verifyReferences bundle.Assemblies bytes with
            | [] -> ()
            | problems -> failwith (String.Join("\n", List.truncate 10 problems))
        bundle
