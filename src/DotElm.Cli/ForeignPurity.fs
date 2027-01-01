/// The hand-written methods of a library that was just built are checked. Their code is not loaded into the context of
/// the program.
module internal DotElm.Cli.ForeignPurity

open System
open System.CodeDom.Compiler
open System.IO
open System.Reflection
open System.Runtime.Loader
open System.Text.Json
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Core

let private isGenerated (kind: Type) =
    kind.GetCustomAttributesData()
    |> Seq.exists (fun attribute ->
        attribute.AttributeType = typeof<GeneratedCodeAttribute>
        && (attribute.ConstructorArguments[0].Value :?> string) = "dotelm bind")

let rec private describesWork (kind: Type) =
    if not kind.IsGenericType then
        false
    else
        let definition = kind.GetGenericTypeDefinition()
        definition = typedefof<Task<_, _>>
        || definition = typedefof<Cmd<_>>
        || definition = typedefof<Sub<_>>
        || (definition = typedefof<DotElm.Fn<_, _>> && describesWork (kind.GetGenericArguments()[1]))

type private Bound = { Name: string; Method: MethodInfo; IsWork: bool }

let private bound (assembly: Assembly) = [
    for kind in assembly.GetTypes() do
        if not (isGenerated kind) then
            let flags =
                BindingFlags.DeclaredOnly ||| BindingFlags.Static ||| BindingFlags.Public ||| BindingFlags.NonPublic
            for method in kind.GetMethods flags do
                for attribute in method.GetCustomAttributesData() do
                    if attribute.AttributeType = typeof<DotElm.ElmAttribute> then
                        {
                            Name = attribute.ConstructorArguments[0].Value :?> string
                            Method = method
                            IsWork = describesWork method.ReturnType
                        }
]

/// What the library's Elm says: the functions with `pure`, and the reason behind the word.
type Claims = Map<string, string option>

type Found = { Mistakes: string list; Warnings: string list }

let private look (claims: Claims) assembly =
    let reasonOf name = Map.tryFind name claims |> Option.flatten
    let found = [
        for claim in bound assembly |> List.sortBy _.Name do
            match Purity.inspect claim.Method with
            | Purity.Answer.NotPure(path, why) ->
                let details = Purity.describe path why
                let problem, fix =
                    if claim.IsWork then
                        "works before its task runs", "Do this in the work that the task describes."
                    else
                        "not pure", "Give a Task that does this when it runs."
                Error $"{claim.Name}: {Purity.notPureCode}: {problem}: {details}. {fix}"
            // What a description of work will do is not known, and nobody has to know it here.
            | Purity.Answer.NotKnown(path, why) when not claim.IsWork && (reasonOf claim.Name).IsNone ->
                Error(claim.Name + ": " + Purity.notKnown (Purity.describe path why) "give a Task")
            | Purity.Answer.Pure when (reasonOf claim.Name).IsSome -> Ok $"{claim.Name}: warning: {Purity.needless}"
            | _ -> ()
    ]
    let mistakes =
        found
        |> List.choose (function
            | Error text -> Some text
            | Ok _ -> None)
    { Mistakes = mistakes; Warnings = List.choose Result.toOption found }

let check claims target =
    let context = new AssemblyLoadContext("foreign purity", isCollectible = true)
    let load path =
        use source = File.OpenRead path
        context.LoadFromStream source
    try
        try
            let path = Path.GetFullPath target
            let resolver = AssemblyDependencyResolver path
            context.add_Resolving (fun _ name ->
                match resolver.ResolveAssemblyToPath name with
                | null -> null
                // Keep the installed location as evidence that this is shared framework code.
                | dependency when PurityEffects.isSharedPath dependency -> context.LoadFromAssemblyPath dependency
                | dependency -> load dependency)
            load path |> look claims
        with
        | :? OutOfMemoryException -> reraise ()
        // Of what is not there or damaged nothing is known, so that every claim needs its reason.
        | :? SystemException as problem ->
            let why = $"{Purity.notKnownCode}: could not inspect the library ({problem.GetType().Name})"
            match [ for KeyValue(name, reason) in claims -> name, reason ] |> List.filter (snd >> _.IsNone) with
            | [] -> { Mistakes = []; Warnings = [ $"warning {why}." ] }
            | unexplained ->
                let names = unexplained |> List.map fst |> String.concat ", "
                { Mistakes = [ $"{why}, and nothing says why these are pure: {names}." ]; Warnings = [] }
    finally
        context.Unload()

let private nothingElse: Native.Own = {
    RepeatedImports = Settings.RepeatedImports.Refused
    Unwritten = Settings.Unwritten.NotAsked
    Folders = []
    Code = []
    Listed = None
    IsLibrary = true
}

let claimsOf (folder: string) : Flow<Host, string, Claims> = flow {
    let! hasElm = FileSystem.directoryExists (Path.Combine(folder, "src")) |> Flow.mapError string
    if not hasElm then
        return Map.empty
    else
        let! reply = Native.said folder nothingElse Project.Part.Program [] "claims-by-hand"
        use document = JsonDocument.Parse reply
        return
            document.RootElement.EnumerateArray()
            |> Seq.map (fun claim ->
                let reason = claim.GetProperty("reason").GetString()
                claim.GetProperty("function").GetString(), Option.ofObj reason)
            |> Map.ofSeq
}

/// The assembly with a library's own .NET code, which does what its Elm says of it.
let assembly (folder: string) : Flow<Host, string, string option> =
    let accept (project: string) (target: string) = flow {
        let! claims = claimsOf folder
        let purity = check claims target
        for warning in purity.Warnings do
            Say.asideLine $"{project}: {warning}"
        if not purity.Mistakes.IsEmpty then
            return! Error(purity.Mistakes |> List.map (fun mistake -> $"{project}: {mistake}") |> String.concat "\n")
    }
    Libraries.assembly accept folder
